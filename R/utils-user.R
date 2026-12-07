# ==============================================================================
# File: R/utils-user_auth.R
# Purpose: User identity resolution, session extraction, login helpers & high-level wrappers for granting and revoking application roles
#
# Functions:
#   - utils_convert_email_to_ad_token() : Derive legacy AD token from email
#   - utils_resolve_user()              : Resolve or JIT-provision canonical user_id
#   - utils_get_user()                  : Extract active username/email token
#   - utils_get_user_roles()            : Fetch active role names for a user
#   - utils_user_has_permission()       : Check feature permission flag (see note)
#   - utils_record_login()              : Resolve user and log initial page load
#   - assign_user_role() : Grant a named role to a user and write an audit entry
#   - revoke_user_role() : Revoke a named role from a user and write an audit entry
#
# Dependencies: config, shiny, internal (db_users_*, db_roles_*, db_analytics_*)
# ==============================================================================

#' Convert Email to AD Username Heuristic
#'
#' Handles:
#'   - Optional digits: 'ben.smith' -> 'bsmith', 'ben7.smith' -> 'bsmith7'
#'   - Hyphenated surnames: 'ben.smith-jones' -> 'bsmith-jones'
#'   - Hyphenated forenames: 'mary-jane.watson' -> 'mwatson'
#'   - Apostrophes: "siobhan.o'connor" -> 'soconnor'
#'
#' @param email Character scalar.
#' @return Character scalar or `NULL` if format cannot be parsed.
#' @export
utils_convert_email_to_ad_token <- function(email) {
  if (is.null(email) || !nzchar(email) || !grepl("@", email, fixed = TRUE)) {
    return(NULL)
  }

  local_part <- strsplit(email, "@")[[1]][1]
  local_part <- gsub("['`]", "", local_part)

  pattern <- "^([a-z][a-z0-9_-]*?)([0-9]*)\\.([a-z0-9_-]+)$"

  if (grepl(pattern, local_part, perl = TRUE)) {
    first_char <- substr(sub(pattern, "\\1", local_part, perl = TRUE), 1, 1)
    digits <- sub(pattern, "\\2", local_part, perl = TRUE)
    surname <- sub(pattern, "\\3", local_part, perl = TRUE)

    return(paste0(first_char, surname, digits))
  }

  NULL
}

#' Resolve or Provision User Identity from Session Token
#'
#' Resolves an authenticated user token into an internal integer `user_id`:
#' 1. Looks up existing profile by canonical email via [db_users_get_by_email()].
#' 2. Evaluates AD username heuristics (e.g., `bsmith7`) via
#'    [db_users_get_by_username()] and links email if matched.
#' 3. Just-in-time provisions new profiles via [db_users_insert()] if neither exists.
#'
#' @param login_token Character scalar. Authenticated email address or token.
#' @return Integer scalar. Canonical primary key `user_id` (`1L` for Guest or fallback).
#' @export
utils_resolve_user <- function(login_token) {
  log_event("Starting utils_resolve_user", debug = TRUE)
  on.exit(log_event("Finished utils_resolve_user"), add = TRUE)

  if (
    is.null(login_token) ||
      !nzchar(login_token) ||
      identical(login_token, "Guest")
  ) {
    log_event(
      "Login token is missing or 'Guest'. Defaulting to guest user_id = 1L.",
      debug = TRUE
    )
    return(1L)
  }

  login_email <- tolower(trimws(login_token))

  # 1. Check if user already exists by Email
  log_event(
    paste0("Checking user table for existing email: ", login_email),
    debug = TRUE
  )
  email_profile <- db_users_get_by_email(login_email)

  if (!is.null(email_profile) && nrow(email_profile) > 0L) {
    target_uid <- as.integer(email_profile$user_id[1])
    log_event(
      paste0("Found existing record by email. user_id: ", target_uid),
      debug = TRUE
    )
    return(target_uid)
  }

  # 2. Check AD Username heuristic (e.g. bsmith7)
  log_event("Email not registered. Evaluating AD heuristics.", debug = TRUE)
  ad_token_guess <- utils_convert_email_to_ad_token(login_email)

  if (!is.null(ad_token_guess)) {
    log_event(
      paste0("Derived AD username heuristic: ", ad_token_guess),
      debug = TRUE
    )
    ad_profile <- db_users_get_by_username(ad_token_guess)

    if (!is.null(ad_profile) && nrow(ad_profile) > 0L) {
      target_uid <- as.integer(ad_profile$user_id[1])
      log_event(
        paste0(
          "Matched legacy AD record. Linking email to user_id: ",
          target_uid
        ),
        debug = TRUE
      )
      db_users_update_email(user_id = target_uid, email = login_email)
      return(target_uid)
    }
  }

  # 3. Neither exists: Just-in-Time Provisioning
  log_event(
    paste0(
      "No existing account found. JIT provisioning user for: ",
      login_email
    ),
    debug = TRUE
  )

  default_username <- if (!is.null(ad_token_guess)) {
    ad_token_guess
  } else {
    strsplit(login_email, "@")[[1]][1]
  }

  new_uid <- db_users_insert(
    username = default_username,
    email = login_email
  ) %||%
    1L

  log_event(paste0("JIT Provisioning complete. New user_id: ", new_uid))
  as.integer(new_uid)
}

#' Get Current Portal Username Token
#'
#' Retrieves identity from Posit Connect headers, config override, or fallback.
#'
#' @param session Optional Shiny session object.
#' @param fallback Character scalar. Defaults to `"Guest"`.
#' @return Character scalar representing the active identity token.
#' @export
utils_get_user <- function(session = NULL, fallback = "Guest") {
  log_event("Starting utils_get_user session resolution", debug = TRUE)

  if (is.null(session)) {
    session <- tryCatch(
      shiny::getDefaultReactiveDomain(),
      error = function(e) NULL
    )
  }

  if (!is.null(session) && !is.null(session$user) && nzchar(session$user)) {
    return(session$user)
  }

  emulate_user <- tryCatch(config::get("emulate_user"), error = function(e) {
    NULL
  })
  if (!is.null(emulate_user) && nzchar(emulate_user)) {
    return(emulate_user)
  }

  fallback
}

#' Retrieve App-Specific User Roles
#'
#' @param user_id Integer scalar. Primary key identifier.
#' @return Character vector of active roles.
#' @export
utils_get_user_roles <- function(user_id) {
  log_event("Starting utils_get_user_roles", debug = TRUE)
  on.exit(log_event("Finished utils_get_user_roles"), add = TRUE)

  if (is.null(user_id) || identical(as.integer(user_id), 1L)) {
    return(character(0))
  }

  app_id <- utils_get_app_id()
  db_roles_get_user_roles_by_app(user_id = user_id, app_id = app_id)
}

#' Record a User Login Event (Universal)
#'
#' Orchestrates resolving the `user_id` and recording the initial page load event.
#'
#' @param user Character scalar. Raw identity token from session headers.
#' @return Integer scalar. Canonical primary key `user_id`.
#' @export
utils_record_login <- function(user = "Guest") {
  log_event("Starting utils_record_login orchestrator", debug = TRUE)
  on.exit(log_event("Finished utils_record_login orchestrator"), add = TRUE)

  target_user_id <- utils_resolve_user(user)

  db_analytics_insert(
    user_id = target_user_id,
    page_name = "Home page",
    action_type = "Load",
    action_sub_type = "Initial Load",
    app_id = utils_get_app_id(),
    env_id = utils_resolve_env_id()
  )

  target_user_id
}

#' Grant Application Access Permission
#'
#' Resolves `role_name` to its `role_id` via [db_roles_get_all()], grants or
#' reactivates the assignment via [db_roles_insert_assignment()], and writes a
#' system audit trail entry via [db_audit_insert()].
#'
#' @param target_user_id Integer scalar. The user ID receiving the role.
#' @param role_name Character scalar. Programmatic role key (e.g., `"admin"`).
#' @param admin_user_id Integer scalar. User ID of the administrator granting access.
#'
#' @return Logical scalar. `TRUE` if the assignment succeeded, `FALSE` otherwise.
#' @seealso [revoke_user_role()], [db_roles_insert_assignment()], [db_audit_insert()]
#' @export
assign_user_role <- function(target_user_id, role_name, admin_user_id) {
  log_event("Starting assign_user_role", debug = TRUE)
  on.exit(log_event("Finished assign_user_role"), add = TRUE)

  shiny::req(target_user_id, role_name, admin_user_id)
  app_id <- utils_get_app_id()

  roles_df <- db_roles_get_all()
  if (is.null(roles_df) || nrow(roles_df) == 0L) {
    warning("Failed to retrieve roles from roles_config.")
    return(FALSE)
  }

  role_idx <- which(roles_df$role_name == role_name)
  if (length(role_idx) == 0L) {
    warning("Role '", role_name, "' does not exist in roles_config.")
    return(FALSE)
  }

  role_id <- as.integer(roles_df$role_id[role_idx[1]])

  rows_changed <- db_roles_insert_assignment(
    user_id = target_user_id,
    role_id = role_id,
    app_id = app_id,
    assigned_by = admin_user_id
  )

  if (rows_changed > 0L) {
    db_audit_insert(
      user_id = admin_user_id,
      action_type = "INSERT",
      target_table = "user_role_assignments",
      record_id = target_user_id,
      action_summary = sprintf(
        "Assigned role '%s' to user_id %d.",
        role_name,
        as.integer(target_user_id)
      ),
      app_id = app_id
    )
    return(TRUE)
  }

  warning(
    "db_roles_insert_assignment reported 0 rows changed. Assignment skipped."
  )
  FALSE
}

#' Revoke Application Access Permission
#'
#' Resolves `role_name` to its `role_id` via [db_roles_get_all()], soft-deletes
#' the active assignment via [db_roles_revoke_assignment()], and writes a system
#' audit trail entry via [db_audit_insert()].
#'
#' @param target_user_id Integer scalar. The user ID losing the role.
#' @param role_name Character scalar. Programmatic role key to revoke.
#' @param admin_user_id Integer scalar. User ID of the executing administrator.
#'
#' @return Logical scalar. `TRUE` if the revocation succeeded, `FALSE` otherwise.
#' @seealso [assign_user_role()], [db_roles_revoke_assignment()], [db_audit_insert()]
#' @export
revoke_user_role <- function(target_user_id, role_name, admin_user_id) {
  log_event("Starting revoke_user_role", debug = TRUE)
  on.exit(log_event("Finished revoke_user_role"), add = TRUE)

  shiny::req(target_user_id, role_name, admin_user_id)
  app_id <- utils_get_app_id()

  roles_df <- db_roles_get_all()
  if (is.null(roles_df) || nrow(roles_df) == 0L) {
    warning("Failed to retrieve roles from roles_config.")
    return(FALSE)
  }

  role_idx <- which(roles_df$role_name == role_name)
  if (length(role_idx) == 0L) {
    warning("Role '", role_name, "' does not exist in roles_config.")
    return(FALSE)
  }

  role_id <- as.integer(roles_df$role_id[role_idx[1]])

  rows_changed <- db_roles_revoke_assignment(
    user_id = target_user_id,
    role_id = role_id,
    app_id = app_id,
    revoked_by = admin_user_id
  )

  if (rows_changed > 0L) {
    db_audit_insert(
      user_id = admin_user_id,
      action_type = "UPDATE",
      target_table = "user_role_assignments",
      record_id = target_user_id,
      action_summary = sprintf(
        "Revoked role '%s' from user_id %d.",
        role_name,
        as.integer(target_user_id)
      ),
      app_id = app_id
    )
    return(TRUE)
  }

  warning(
    "db_roles_revoke_assignment reported 0 rows changed. Revocation skipped."
  )
  FALSE
}
