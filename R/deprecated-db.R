# ==============================================================================
# File: R/deprecated-db.R
# Purpose: Backward-compatibility wrappers for renamed database functions
#
# Rule: Only place retired function names in this file. Never add a stub whose
# name still exists in R/db-*.R.
# ==============================================================================

# ------------------------------------------------------------------------------
# Legacy User Functions (Migrated to R/db-user.R)
# ------------------------------------------------------------------------------

#' Legacy User Lookup by ID (Deprecated)
#' @description Deprecated wrapper for [db_users_get_by_id()].
#' @param user_id Integer scalar. Primary key identifier.
#' @return A `data.frame` containing user details, or an empty `data.frame` on error.
#' @export
db_get_user_by_id <- function(user_id) {
  .Deprecated(
    new = "db_users_get_by_id",
    package = "dauPortalTools",
    msg = "db_get_user_by_id() is deprecated; use db_users_get_by_id() instead."
  )
  db_users_get_by_id(user_id = user_id) %||% data.frame()
}

#' Legacy User Lookup by Email (Deprecated)
#' @description Deprecated wrapper for [db_users_get_by_email()].
#' @param email Character scalar. Canonical email address.
#' @return A `data.frame` containing matching user records, or an empty `data.frame`.
#' @export
db_get_user_by_email <- function(email) {
  .Deprecated(
    new = "db_users_get_by_email",
    package = "dauPortalTools",
    msg = "db_get_user_by_email() is deprecated; use db_users_get_by_email() instead."
  )
  db_users_get_by_email(email = email) %||% data.frame()
}

#' Legacy User Lookup by Username (Deprecated)
#' @description Deprecated wrapper for [db_users_get_by_username()].
#' @param username Character scalar. Legacy AD username token.
#' @return A `data.frame` containing matching user records, or an empty `data.frame`.
#' @export
db_get_user_by_username <- function(username) {
  .Deprecated(
    new = "db_users_get_by_username",
    package = "dauPortalTools",
    msg = "db_get_user_by_username() is deprecated; use db_users_get_by_username() instead."
  )
  db_users_get_by_username(username = username) %||% data.frame()
}

#' Legacy User Email Alias Lookup (Deprecated)
#' @description Deprecated wrapper for [db_users_get_email_alias()].
#' @param token Character scalar. Shorthand network username alias.
#' @return Character scalar resolved email address, or `NULL`.
#' @export
db_get_user_email_alias <- function(token) {
  .Deprecated(
    new = "db_users_get_email_alias",
    package = "dauPortalTools",
    msg = "db_get_user_email_alias() is deprecated; use db_users_get_email_alias() instead."
  )
  db_users_get_email_alias(token = token)
}

#' Legacy User Provisioning Bridge (Deprecated)
#' @description Deprecated wrapper for [db_users_insert()].
#' @param username Character scalar. Short name or token for the user.
#' @param email Character scalar. Unique canonical email address.
#' @return Integer scalar newly inserted `user_id`, or `1L` on legacy fallback.
#' @export
db_insert_new_user <- function(username, email) {
  .Deprecated(
    new = "db_users_insert",
    package = "dauPortalTools",
    msg = "db_insert_new_user() is deprecated; use db_users_insert() instead."
  )
  db_users_insert(username = username, email = email) %||% 1L
}

#' Legacy User Email Update Bridge (Deprecated)
#' @description Deprecated wrapper for [db_users_update_email()].
#' @param user_id Integer scalar. Primary key user identifier.
#' @param email Character scalar. Canonical email address.
#' @return Integer scalar rows affected.
#' @export
db_update_user_email <- function(user_id, email) {
  .Deprecated(
    new = "db_users_update_email",
    package = "dauPortalTools",
    msg = "db_update_user_email() is deprecated; use db_users_update_email() instead."
  )
  db_users_update_email(user_id = user_id, email = email)
}

#' Legacy User Last Login Update Bridge (Deprecated)
#' @description Deprecated wrapper for [db_users_update_last_login()].
#' @param user_id Integer scalar. Canonical `user_id`.
#' @return Logical scalar (invisibly).
#' @export
db_update_user_last_login <- function(user_id) {
  .Deprecated(
    new = "db_users_update_last_login",
    package = "dauPortalTools",
    msg = "db_update_user_last_login() is deprecated; use db_users_update_last_login() instead."
  )
  db_users_update_last_login(user_id = user_id)
}

# ------------------------------------------------------------------------------
# Legacy Role & Access Control Functions (Migrated to R/db-roles.R)
# ------------------------------------------------------------------------------

#' Legacy Available Roles Lookup (Deprecated)
#' @description Deprecated wrapper for [db_roles_get_all()].
#' @return A `data.frame` with role configurations.
#' @export
db_get_roles <- function() {
  .Deprecated(
    new = "db_roles_get_all",
    package = "dauPortalTools",
    msg = "db_get_roles() is deprecated; use db_roles_get_all() instead."
  )
  db_roles_get_all() %||% data.frame()
}

#' Legacy Reference Table Role Lookup (Deprecated)
#' @description Deprecated wrapper for [db_roles_get_all()].
#' @param conn Optional `DBIConnection` object.
#' @return A `data.frame` containing available role configurations.
#' @export
db_get_available_roles <- function(conn = NULL) {
  .Deprecated(
    new = "db_roles_get_all",
    package = "dauPortalTools",
    msg = "db_get_available_roles() is deprecated; use db_roles_get_all() instead."
  )
  db_roles_get_all(conn = conn) %||% data.frame()
}

#' Legacy Application Users Lookup (Deprecated)
#' @description Deprecated wrapper for [db_roles_get_app_users()].
#' @param app_id Integer scalar. Application identifier. Defaults to [utils_get_app_id()].
#' @return A `data.frame` of users and assigned roles.
#' @export
db_get_app_users <- function(app_id = utils_get_app_id()) {
  .Deprecated(
    new = "db_roles_get_app_users",
    package = "dauPortalTools",
    msg = "db_get_app_users() is deprecated; use db_roles_get_app_users() instead."
  )
  db_roles_get_app_users(app_id = app_id) %||% data.frame()
}

#' Legacy Access Control Matrix Query (Deprecated)
#' @description Deprecated wrapper for [db_roles_get_app_users_matrix()].
#' @param conn Optional `DBIConnection` object. Defaults to `NULL`.
#' @param app_id Integer scalar. Application context filter. Defaults to [utils_get_app_id()].
#' @return A `data.frame` listing assigned users and current roles.
#' @export
db_get_app_users_matrix <- function(
  conn = NULL,
  app_id = utils_get_app_id()
) {
  .Deprecated(
    new = "db_roles_get_app_users_matrix",
    package = "dauPortalTools",
    msg = "db_get_app_users_matrix() is deprecated; use db_roles_get_app_users_matrix() instead."
  )
  db_roles_get_app_users_matrix(app_id = app_id, conn = conn) %||% data.frame()
}

#' Legacy User Roles by App Query (Deprecated)
#' @description Deprecated wrapper for [db_roles_get_user_roles_by_app()].
#' @param user_id Integer scalar. Resolved user profile identifier.
#' @param app_id Integer scalar. App scope key context.
#' @return Character vector of active role names.
#' @export
db_get_user_roles_by_app <- function(user_id, app_id) {
  .Deprecated(
    new = "db_roles_get_user_roles_by_app",
    package = "dauPortalTools",
    msg = "db_get_user_roles_by_app() is deprecated; use db_roles_get_user_roles_by_app() instead."
  )
  db_roles_get_user_roles_by_app(user_id = user_id, app_id = app_id)
}

#' Legacy Role Assignment Audit History Query (Deprecated)
#' @description Deprecated wrapper for [db_roles_get_assignment_history()].
#' @param app_id Integer scalar. Target application scope context.
#' @return A `data.frame` containing the assignment history ledger.
#' @export
db_get_user_role_history <- function(app_id) {
  .Deprecated(
    new = "db_roles_get_assignment_history",
    package = "dauPortalTools",
    msg = "db_get_user_role_history() is deprecated; use db_roles_get_assignment_history() instead."
  )
  db_roles_get_assignment_history(app_id = app_id) %||% data.frame()
}

#' Legacy Role Assignment Insert/Merge Bridge (Deprecated)
#' @description Deprecated wrapper for [db_roles_insert_assignment()].
#' @param conn Optional `DBIConnection` object. Defaults to `NULL`.
#' @param user_id Integer scalar. Target user ID receiving the role.
#' @param role_id Integer scalar. ID of the role being assigned.
#' @param app_id Integer scalar. Target application ID scope.
#' @param assigned_by Integer scalar. User ID of the granting administrator.
#' @return Integer scalar rows affected.
#' @export
db_insert_role_assignment <- function(
  conn = NULL,
  user_id,
  role_id,
  app_id,
  assigned_by
) {
  .Deprecated(
    new = "db_roles_insert_assignment",
    package = "dauPortalTools",
    msg = "db_insert_role_assignment() is deprecated; use db_roles_insert_assignment() instead."
  )
  db_roles_insert_assignment(
    user_id = user_id,
    role_id = role_id,
    app_id = app_id,
    assigned_by = assigned_by,
    conn = conn
  )
}

#' Legacy Role Assignment Revoke Bridge (Deprecated)
#' @description Deprecated wrapper for [db_roles_revoke_assignment()].
#' @param conn Optional `DBIConnection` object. Defaults to `NULL`.
#' @param user_id Integer scalar. Target user ID losing the role.
#' @param role_id Integer scalar. ID of the role being revoked.
#' @param app_id Integer scalar. Target application ID scope.
#' @param revoked_by Integer scalar. User ID of the revoking administrator.
#' @return Integer scalar rows affected.
#' @export
db_revoke_role_assignment <- function(
  conn = NULL,
  user_id,
  role_id,
  app_id,
  revoked_by
) {
  .Deprecated(
    new = "db_roles_revoke_assignment",
    package = "dauPortalTools",
    msg = "db_revoke_role_assignment() is deprecated; use db_roles_revoke_assignment() instead."
  )
  db_roles_revoke_assignment(
    user_id = user_id,
    role_id = role_id,
    app_id = app_id,
    revoked_by = revoked_by,
    conn = conn
  )
}

#' Legacy User Role Replacement Bridge (Deprecated)
#' @description Deprecated wrapper for [db_roles_update_user_role()].
#' @param user_id Integer scalar. Target user ID.
#' @param role_id Integer scalar. New role ID.
#' @param app_id Integer scalar. Application ID.
#' @param assigned_by Integer scalar. Admin user ID making the change.
#' @return Integer scalar rows affected.
#' @export
db_update_user_role <- function(user_id, role_id, app_id, assigned_by) {
  .Deprecated(
    new = "db_roles_update_user_role",
    package = "dauPortalTools",
    msg = "db_update_user_role() is deprecated; use db_roles_update_user_role() instead."
  )
  db_roles_update_user_role(
    user_id = user_id,
    role_id = role_id,
    app_id = app_id,
    assigned_by = assigned_by
  )
}

# ------------------------------------------------------------------------------
# Legacy Significant Change Functions (Migrated to R/db-sig_change.R)
# ------------------------------------------------------------------------------

#' Legacy Significant Change Query with Region Metadata (Deprecated)
#' @description Deprecated wrapper for [db_sigchange_get_all()].
#' @param db_get_query Deprecated. Ignored; queries execute via [utils_db_get_query()].
#' @return A `data.frame` of significant change records with region metadata.
#' @export
db_get_sig_change_w_region <- function(db_get_query = utils_db_get_query) {
  .Deprecated(
    new = "db_sigchange_get_all",
    package = "dauPortalTools",
    msg = "db_get_sig_change_w_region() is deprecated; use db_sigchange_get_all() instead."
  )

  res <- db_sigchange_get_all()
  if (!is.null(res) && "urn" %in% names(res) && !"URN" %in% names(res)) {
    res$URN <- res$urn
  }
  res
}

# ------------------------------------------------------------------------------
# Legacy Quality Check Functions (Migrated to R/db-quality_helpers.R)
# ------------------------------------------------------------------------------

#' Legacy Active Quality Issue Query (Deprecated)
#' @description Deprecated wrapper for [db_quality_get_data()].
#' @param record Integer scalar or `NULL`. Optional record ID filter.
#' @param db_get_query Deprecated. Ignored; queries execute via [utils_db_get_query()].
#' @return A `data.frame` with legacy Title Case column names.
#' @export
quality_get_data <- function(
  record = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_quality_get_data",
    package = "dauPortalTools",
    msg = "quality_get_data() is deprecated; use db_quality_get_data() instead."
  )

  res <- db_quality_get_data(record = record)
  if (!is.null(res) && nrow(res) > 0L) {
    names(res) <- c(
      "Quality Concern",
      "Description",
      "Date Identified",
      "Last Reviewed"
    )
  }
  res
}

#' Legacy Quality Check Log Insert Bridge (Deprecated)
#' @description Deprecated wrapper for [db_quality_insert_log()].
#' @param quality_check_id Integer scalar. Identifier for the quality check.
#' @param live_issues Integer scalar or `NA`. Active issue count.
#' @param new_issues Integer scalar or `NA`. New issue count.
#' @param closed_issues Integer scalar or `NA`. Closed issue count.
#' @param db_execute Deprecated. Ignored; commands execute via [utils_db_execute()].
#' @return Invisible integer scalar indicating rows affected.
#' @export
quality_add_log <- function(
  quality_check_id,
  live_issues = 0,
  new_issues = 0,
  closed_issues = 0,
  db_execute = utils_db_execute
) {
  .Deprecated(
    new = "db_quality_insert_log",
    package = "dauPortalTools",
    msg = "quality_add_log() is deprecated; use db_quality_insert_log() instead."
  )

  db_quality_insert_log(
    quality_check_id = quality_check_id,
    live_issues = live_issues,
    new_issues = new_issues,
    closed_issues = closed_issues
  )
}

#' Legacy Quality Dashboard Records Query (Deprecated)
#' @description Deprecated wrapper for [db_quality_get_dashboard_records()].
#' @param app_id Integer scalar or `NULL`. Optional application ID filter.
#' @param db_get_query Deprecated. Ignored; queries execute via [utils_db_get_query()].
#' @return A `data.frame` of active quality issues for dashboard display.
#' @export
quality_get_dashboard_records <- function(
  app_id = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_quality_get_dashboard_records",
    package = "dauPortalTools",
    msg = "quality_get_dashboard_records() is deprecated; use db_quality_get_dashboard_records() instead."
  )

  db_quality_get_dashboard_records(app_id = app_id)
}

# ------------------------------------------------------------------------------
# Legacy Portal Message Functions (Migrated to R/db-messages.R)
# ------------------------------------------------------------------------------

#' Legacy Active Portal Messages Query (Deprecated)
#' @description Deprecated wrapper for [db_messages_get_active()].
#' @param app_id Optional integer scalar. Defaults to [utils_get_app_id()].
#' @return A `data.frame` containing active portal messages, or an empty `data.frame` on error.
#' @export
db_get_portal_messages <- function(app_id = utils_get_app_id()) {
  .Deprecated(
    new = "db_messages_get_active",
    package = "dauPortalTools",
    msg = "db_get_portal_messages() is deprecated; use db_messages_get_active() instead."
  )
  db_messages_get_active(app_id = app_id) %||% data.frame()
}

#' Legacy Add Portal Message Bridge (Deprecated)
#' @description Deprecated wrapper for [db_messages_insert()].
#' @param message_text Character scalar. Message body to display.
#' @param priority Integer scalar. Message priority. Defaults to `1`.
#' @param user_id Integer scalar. Creator user ID.
#' @param force_catch_all Logical scalar. Global catch-all flag. Defaults to `FALSE`.
#' @return Logical scalar (invisibly).
#' @export
db_add_portal_message <- function(
  message_text,
  priority = 1,
  user_id,
  force_catch_all = FALSE
) {
  .Deprecated(
    new = "db_messages_insert",
    package = "dauPortalTools",
    msg = "db_add_portal_message() is deprecated; use db_messages_insert() instead."
  )
  db_messages_insert(
    message_text = message_text,
    user_id = user_id,
    priority = priority,
    force_catch_all = force_catch_all
  )
}

#' Legacy Edit Portal Message Bridge (Deprecated)
#' @description Deprecated wrapper for [db_messages_update()].
#' @param message_id Integer scalar. Primary key identifier.
#' @param message_text Optional character scalar. Updated message body.
#' @param priority Optional integer scalar. Updated priority level.
#' @param force_catch_all Optional logical scalar. Global catch-all flag.
#' @param is_active Optional logical scalar. Visibility status.
#' @param user_id Integer scalar. Modifying administrator user ID.
#' @return Logical scalar (invisibly).
#' @export
db_edit_portal_message <- function(
  message_id,
  message_text = NULL,
  priority = NULL,
  force_catch_all = NULL,
  is_active = NULL,
  user_id
) {
  .Deprecated(
    new = "db_messages_update",
    package = "dauPortalTools",
    msg = "db_edit_portal_message() is deprecated; use db_messages_update() instead."
  )
  db_messages_update(
    message_id = message_id,
    user_id = user_id,
    message_text = message_text,
    priority = priority,
    force_catch_all = force_catch_all,
    is_active = is_active
  )
}

#' Legacy Deactivate Portal Message Bridge (Deprecated)
#' @description Deprecated wrapper for [db_messages_deactivate()].
#' @param message_id Integer scalar. Primary key identifier.
#' @param user_id Integer scalar. Deactivating administrator user ID.
#' @return Logical scalar (invisibly).
#' @export
db_deactivate_portal_message <- function(message_id, user_id) {
  .Deprecated(
    new = "db_messages_deactivate",
    package = "dauPortalTools",
    msg = "db_deactivate_portal_message() is deprecated; use db_messages_deactivate() instead."
  )
  db_messages_deactivate(
    message_id = message_id,
    user_id = user_id
  )
}

# ------------------------------------------------------------------------------
# Legacy App Analytics & Audit Log Functions (Migrated to R/db-analytics.R)
# ------------------------------------------------------------------------------

#' Legacy Clickstream Telemetry Insert Bridge (Deprecated)
#' @description Deprecated wrapper for [db_analytics_insert()].
#' @param user_id Integer scalar. Canonical user ID.
#' @param app_id Integer scalar. Application ID.
#' @param env_id Integer scalar. Environment ID.
#' @param page_name Character scalar. View/page name.
#' @param action_type Character scalar. Action verb.
#' @param action_sub_type Optional character scalar. Supplemental detail.
#' @return Integer scalar rows affected.
#' @export
db_insert_app_analytics <- function(
  user_id,
  app_id,
  env_id,
  page_name,
  action_type,
  action_sub_type = NULL
) {
  .Deprecated(
    new = "db_analytics_insert",
    package = "dauPortalTools",
    msg = "db_insert_app_analytics() is deprecated; use db_analytics_insert() instead."
  )
  db_analytics_insert(
    user_id = user_id,
    page_name = page_name,
    action_type = action_type,
    action_sub_type = action_sub_type,
    app_id = app_id,
    env_id = env_id
  )
}

#' Legacy Download Telemetry Bridge (Deprecated)
#' @description Deprecated wrapper for [db_analytics_record_download()].
#' @param user Character scalar. Username or email token. Defaults to `"Guest"`.
#' @param page_name Character scalar. Page where download occurred.
#' @param file_name Character scalar. Downloaded file name.
#' @return `NULL`, invisibly.
#' @export
db_record_download <- function(user = "Guest", page_name, file_name) {
  .Deprecated(
    new = "db_analytics_record_download",
    package = "dauPortalTools",
    msg = "db_record_download() is deprecated; use db_analytics_record_download() instead."
  )
  db_analytics_record_download(
    page_name = page_name,
    file_name = file_name,
    user = user
  )
  invisible(NULL)
}

#' Legacy App Download Tracking Bridge (Deprecated)
#' @description Deprecated wrapper for [db_analytics_record_download()].
#' @param user Character scalar. Username or email token. Defaults to `"Guest"`.
#' @param page_name Character scalar. Page where download occurred.
#' @param file_name Character scalar. Downloaded file name.
#' @return `NULL`, invisibly.
#' @export
record_download <- function(user = "Guest", page_name, file_name) {
  .Deprecated(
    new = "db_analytics_record_download",
    package = "dauPortalTools",
    msg = "record_download() is deprecated; use db_analytics_record_download() instead."
  )
  db_analytics_record_download(
    page_name = page_name,
    file_name = file_name,
    user = user
  )
  invisible(NULL)
}

#' Legacy Login Telemetry Bridge (Deprecated)
#' @description Deprecated wrapper for [db_analytics_record_login()].
#' @param user Character scalar. Username or email token. Defaults to `"Guest"`.
#' @return Integer scalar `user_id`, or `NULL` on error.
#' @export
db_record_login <- function(user = "Guest") {
  .Deprecated(
    new = "db_analytics_record_login",
    package = "dauPortalTools",
    msg = "db_record_login() is deprecated; use db_analytics_record_login() instead."
  )
  db_analytics_record_login(user = user)
}

#' Legacy App Login Tracking Bridge (Deprecated)
#' @description Deprecated wrapper for [db_analytics_record_login()].
#' @param user Character scalar. Username or email token. Defaults to `"Guest"`.
#' @return Integer scalar `user_id`, or `NULL` on error.
#' @export
record_login <- function(user = "Guest") {
  .Deprecated(
    new = "db_analytics_record_login",
    package = "dauPortalTools",
    msg = "record_login() is deprecated; use db_analytics_record_login() instead."
  )
  db_analytics_record_login(user = user)
}

#' Legacy System Audit Log Writer (Deprecated)
#' @description Deprecated wrapper for [db_analytics_insert_audit_log()].
#' @param user_id Integer scalar. Canonical user ID executing the action.
#' @param action_type Character scalar. Action classification.
#' @param target_table Character scalar. Physical database table altered.
#' @param record_id Optional character or integer scalar. Primary key identifier.
#' @param action_summary Character scalar. Narrative summary of the change.
#' @return Integer scalar rows affected (`0L` on error).
#' @export
db_write_audit_log <- function(
  user_id,
  action_type,
  target_table,
  record_id = NULL,
  action_summary
) {
  .Deprecated(
    new = "db_analytics_insert_audit_log",
    package = "dauPortalTools",
    msg = "db_write_audit_log() is deprecated; use db_analytics_insert_audit_log() instead."
  )
  db_analytics_insert_audit_log(
    user_id = user_id,
    action_type = action_type,
    target_table = target_table,
    action_summary = action_summary,
    record_id = record_id
  )
}

#' Legacy Platform System Audit Log Insert Bridge (Deprecated)
#' @description Deprecated wrapper for [db_analytics_insert_audit_log()].
#' @param conn Optional `DBIConnection` object.
#' @param app_id Integer scalar. Application ID.
#' @param user_id Integer scalar. Canonical user ID.
#' @param env_id Integer scalar. Environment ID.
#' @param action_type Character scalar. Database mutation operation.
#' @param target_table Character scalar. Physical table modified.
#' @param record_id Optional character or integer scalar. Altered row primary key.
#' @param action_summary Character scalar. Narrative summary.
#' @return Integer scalar rows affected (`0L` on error).
#' @export
db_insert_audit_log <- function(
  conn = NULL,
  app_id,
  user_id,
  env_id,
  action_type,
  target_table,
  record_id = NULL,
  action_summary
) {
  .Deprecated(
    new = "db_analytics_insert_audit_log",
    package = "dauPortalTools",
    msg = "db_insert_audit_log() is deprecated; use db_analytics_insert_audit_log() instead."
  )
  db_analytics_insert_audit_log(
    user_id = user_id,
    action_type = action_type,
    target_table = target_table,
    action_summary = action_summary,
    record_id = record_id,
    app_id = app_id,
    env_id = env_id,
    conn = conn
  )
}

#' Legacy Aggregated Application Usage Summary Query (Deprecated)
#' @description Deprecated wrapper for [db_analytics_get_summary()].
#' @param conn Optional `DBIConnection` object.
#' @param app_id Integer scalar. Target application ID.
#' @param days_back Integer scalar. Trailing lookback window in days. Defaults to `30`.
#' @return A `data.frame` with usage summary metrics, or an empty `data.frame` on error.
#' @export
db_get_analytics_summary <- function(conn = NULL, app_id, days_back = 30) {
  .Deprecated(
    new = "db_analytics_get_summary",
    package = "dauPortalTools",
    msg = "db_get_analytics_summary() is deprecated; use db_analytics_get_summary() instead."
  )
  db_analytics_get_summary(
    app_id = app_id,
    days_back = days_back,
    conn = conn
  ) %||%
    data.frame()
}

# ------------------------------------------------------------------------------
# Legacy RISE U Event Functions (Migrated to R/db-ru_events.R)
# ------------------------------------------------------------------------------

#' Legacy RISE U Event Types Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_get_types()].
#' @param ruevt_id Optional integer scalar. Event type ID filter.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ru_get_event_types <- function(
  ruevt_id = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_events_get_types",
    package = "dauPortalTools",
    msg = "db_ru_get_event_types() is deprecated; use db_ru_events_get_types() instead."
  )
  db_ru_events_get_types(ruevt_id = ruevt_id)
}

#' Legacy RISE U Event Type Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_insert_type()].
#' @param name Character scalar. Event type name.
#' @param description Optional character scalar. Event type description.
#' @param user_id Character or integer scalar. Creator identifier.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ru_add_event_type <- function(
  name,
  description = NULL,
  user_id,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_events_insert_type",
    package = "dauPortalTools",
    msg = "db_ru_add_event_type() is deprecated; use db_ru_events_insert_type() instead."
  )
  db_ru_events_insert_type(
    name = name,
    description = description,
    user_id = user_id
  )
}

#' Legacy RISE U Event Type Update (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_update_type()].
#' @param ruevt_id Integer scalar. Event type ID.
#' @param name Character scalar. Updated name.
#' @param description Character scalar. Updated description.
#' @param user_id Optional character or integer scalar. Modifier identifier.
#' @export
db_ru_update_event_type <- function(
  ruevt_id,
  name,
  description,
  user_id = NULL
) {
  .Deprecated(
    new = "db_ru_events_update_type",
    package = "dauPortalTools",
    msg = "db_ru_update_event_type() is deprecated; use db_ru_events_update_type() instead."
  )
  db_ru_events_update_type(
    ruevt_id = ruevt_id,
    name = name,
    description = description,
    user_id = user_id
  )
}

#' Legacy RISE U Event Master Lookup (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_get_master()].
#' @param event_master_id Integer scalar. Event type ID.
#' @export
db_ru_get_event_master <- function(event_master_id) {
  .Deprecated(
    new = "db_ru_events_get_master",
    package = "dauPortalTools",
    msg = "db_ru_get_event_master() is deprecated; use db_ru_events_get_master() instead."
  )
  shiny::req(event_master_id)
  df <- db_ru_events_get_master(event_master_id = event_master_id)
  shiny::req(!is.null(df), nrow(df) > 0L)
  df
}

#' Legacy RISE U Event Master Record Lookup (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_get_master()].
#' @param event_master_id Integer scalar. Event type ID.
#' @export
db_ru_get_event_master_record <- function(event_master_id) {
  .Deprecated(
    new = "db_ru_events_get_master",
    package = "dauPortalTools",
    msg = "db_ru_get_event_master_record() is deprecated; use db_ru_events_get_master() instead."
  )
  shiny::req(event_master_id)
  df <- db_ru_events_get_master(event_master_id = event_master_id)
  shiny::req(!is.null(df), nrow(df) > 0L)
  df
}

#' Legacy RISE U Event Sub-Varieties Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_get_sub_varieties()].
#' @param ruevt_id Optional integer scalar. Parent event type ID.
#' @export
db_ru_get_event_sub_varieties <- function(ruevt_id = NULL) {
  .Deprecated(
    new = "db_ru_events_get_sub_varieties",
    package = "dauPortalTools",
    msg = "db_ru_get_event_sub_varieties() is deprecated; use db_ru_events_get_sub_varieties() instead."
  )
  db_ru_events_get_sub_varieties(ruevt_id = ruevt_id)
}

#' Legacy RISE U Event Sub-Variety Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_insert_sub_variety()].
#' @param ruevt_id Integer scalar. Parent event type ID.
#' @param name Character scalar. Sub-variety name.
#' @param description Optional character scalar. Sub-variety description.
#' @param user_id Optional character or integer scalar. Creator identifier.
#' @export
db_ru_add_event_sub_variety <- function(
  ruevt_id,
  name,
  description = NULL,
  user_id = NULL
) {
  .Deprecated(
    new = "db_ru_events_insert_sub_variety",
    package = "dauPortalTools",
    msg = "db_ru_add_event_sub_variety() is deprecated; use db_ru_events_insert_sub_variety() instead."
  )
  db_ru_events_insert_sub_variety(
    ruevt_id = ruevt_id,
    name = name,
    description = description,
    user_id = user_id
  )
}

#' Legacy RISE U Events Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_get_filtered()].
#' @param ruev_id Optional integer scalar. Event ID filter.
#' @param entity_id Optional character or integer scalar. Entity ID filter.
#' @param entity_type Optional character scalar. Entity type filter.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ru_get_events <- function(
  ruev_id = NULL,
  entity_id = NULL,
  entity_type = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_events_get_filtered",
    package = "dauPortalTools",
    msg = "db_ru_get_events() is deprecated; use db_ru_events_get_filtered() instead."
  )
  db_ru_events_get_filtered(
    ruev_id = ruev_id,
    entity_id = entity_id,
    entity_type = entity_type
  )
}

#' Legacy RISE U Event Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_insert()].
#' @param event_type_id Integer scalar. Event type ID.
#' @param event_sub_variety_id Integer scalar. Event sub-variety ID.
#' @param entity_id Character or integer scalar. Target entity ID.
#' @param entity_type Character scalar. Target entity type.
#' @param event_date Date or character scalar. Event date.
#' @param summary_notes Optional character scalar. Summary notes.
#' @param user_id Optional character or integer scalar. Creator identifier.
#' @export
db_ru_add_event <- function(
  event_type_id,
  event_sub_variety_id = 0,
  entity_id,
  entity_type,
  event_date,
  summary_notes = NULL,
  user_id = NULL
) {
  .Deprecated(
    new = "db_ru_events_insert",
    package = "dauPortalTools",
    msg = "db_ru_add_event() is deprecated; use db_ru_events_insert() instead."
  )
  db_ru_events_insert(
    event_type_id = event_type_id,
    event_sub_variety_id = event_sub_variety_id,
    entity_id = entity_id,
    entity_type = entity_type,
    event_date = event_date,
    summary_notes = summary_notes,
    user_id = user_id
  )
}

#' Legacy RISE U Event Update (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_update()].
#' @param ruev_id Integer scalar. Event ID.
#' @param event_date Date or character scalar. Updated event date.
#' @param is_completed Integer or logical scalar. Completion status flag.
#' @param summary_notes Optional character scalar. Updated summary notes.
#' @param user_id Character or integer scalar. Modifier identifier.
#' @export
db_ru_update_event <- function(
  ruev_id,
  event_date,
  is_completed,
  summary_notes = NULL,
  user_id
) {
  .Deprecated(
    new = "db_ru_events_update",
    package = "dauPortalTools",
    msg = "db_ru_update_event() is deprecated; use db_ru_events_update() instead."
  )
  db_ru_events_update(
    ruev_id = ruev_id,
    event_date = event_date,
    is_completed = is_completed,
    summary_notes = summary_notes,
    user_id = user_id
  )
}

#' Legacy RISE U Event Actions Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_get_actions()].
#' @param ruevt_id Integer scalar. Event type ID.
#' @param ruesv_id Integer scalar. Event sub-variety ID.
#' @export
db_ru_get_event_actions <- function(ruevt_id = 0, ruesv_id = 0) {
  .Deprecated(
    new = "db_ru_events_get_actions",
    package = "dauPortalTools",
    msg = "db_ru_get_event_actions() is deprecated; use db_ru_events_get_actions() instead."
  )
  db_ru_events_get_actions(ruevt_id = ruevt_id, ruesv_id = ruesv_id)
}

#' Legacy RISE U Event Action Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_insert_action()].
#' @param event_type_id Integer scalar. Event type ID.
#' @param action_name Character scalar. Action field name.
#' @param description Character scalar. Action field description.
#' @param rule_type Character scalar. Validation type.
#' @param is_required Integer or logical scalar. Required flag.
#' @param ruesv_id Integer scalar. Sub-variety ID.
#' @param user_id Optional character or integer scalar. Creator identifier.
#' @export
db_ru_add_event_action <- function(
  event_type_id,
  action_name,
  description = "",
  rule_type = "Character",
  is_required = 0,
  ruesv_id = 0,
  user_id = NULL
) {
  .Deprecated(
    new = "db_ru_events_insert_action",
    package = "dauPortalTools",
    msg = "db_ru_add_event_action() is deprecated; use db_ru_events_insert_action() instead."
  )
  db_ru_events_insert_action(
    event_type_id = event_type_id,
    action_name = action_name,
    description = description,
    rule_type = rule_type,
    is_required = is_required,
    ruesv_id = ruesv_id,
    user_id = user_id
  )
}

#' Legacy RISE U Event Action Responses Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_get_action_responses()].
#' @param event_id Integer scalar. Event ID.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ru_get_event_action_responses <- function(
  event_id,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_events_get_action_responses",
    package = "dauPortalTools",
    msg = "db_ru_get_event_action_responses() is deprecated; use db_ru_events_get_action_responses() instead."
  )
  db_ru_events_get_action_responses(event_id = event_id)
}

#' Legacy RISE U Event Action Response Save (Deprecated)
#' @description Deprecated wrapper for [db_ru_events_upsert_action_response()].
#' @param event_id Integer scalar. Event ID.
#' @param rueva_id Integer scalar. Event action blueprint ID.
#' @param response_value Character or scalar value to store.
#' @param user_id Character or integer scalar. Audit identifier.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ru_save_event_action_response <- function(
  event_id,
  rueva_id,
  response_value,
  user_id,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_events_upsert_action_response",
    package = "dauPortalTools",
    msg = "db_ru_save_event_action_response() is deprecated; use db_ru_events_upsert_action_response() instead."
  )
  db_ru_events_upsert_action_response(
    event_id = event_id,
    rueva_id = rueva_id,
    response_value = response_value,
    user_id = user_id
  )
}

# ------------------------------------------------------------------------------
# Legacy RISE U Hub Functions (Migrated to R/db-ru_hubs.R)
# ------------------------------------------------------------------------------

#' Legacy RISE U Hubs Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_filtered()].
#' @param hub_id Optional integer scalar. Hub ID filter.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_get_hubs <- function(hub_id = NULL, db_get_query = utils_db_get_query) {
  .Deprecated(
    new = "db_ru_hubs_get_filtered",
    package = "dauPortalTools",
    msg = "db_ruh_get_hubs() is deprecated; use db_ru_hubs_get_filtered() instead."
  )
  db_ru_hubs_get_filtered(hub_id = hub_id)
}

#' Legacy RISE U Hub Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_insert()].
#' @param hub_name Character scalar. Hub name.
#' @param user_id Character or integer scalar. Creator identifier.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_add_hub <- function(
  hub_name,
  user_id,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_insert",
    package = "dauPortalTools",
    msg = "db_ruh_add_hub() is deprecated; use db_ru_hubs_insert() instead."
  )
  db_ru_hubs_insert(hub_name = hub_name, user_id = user_id)
}

#' Legacy RISE U Hub Update (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_update()].
#' @param hub_id Integer scalar. Hub ID.
#' @param hub_name Character scalar. Updated hub name.
#' @param user_id Character or integer scalar. Modifier identifier.
#' @export
db_ruh_update_hub <- function(hub_id, hub_name, user_id) {
  .Deprecated(
    new = "db_ru_hubs_update",
    package = "dauPortalTools",
    msg = "db_ruh_update_hub() is deprecated; use db_ru_hubs_update() instead."
  )
  db_ru_hubs_update(hub_id = hub_id, hub_name = hub_name, user_id = user_id)
}

#' Legacy RISE U Hub Summary Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_summary()].
#' @export
db_ruh_get_hub_summary <- function() {
  .Deprecated(
    new = "db_ru_hubs_get_summary",
    package = "dauPortalTools",
    msg = "db_ruh_get_hub_summary() is deprecated; use db_ru_hubs_get_summary() instead."
  )
  db_ru_hubs_get_summary()
}

#' Legacy RISE U Hubs Lookup (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_all()].
#' @export
db_hubs_lookup <- function() {
  .Deprecated(
    new = "db_ru_hubs_get_all",
    package = "dauPortalTools",
    msg = "db_hubs_lookup() is deprecated; use db_ru_hubs_get_all() instead."
  )
  res <- db_ru_hubs_get_all()
  if (is.data.frame(res) && nrow(res) > 0L) {
    res[, intersect(c("ruhb_id", "ruhb_name"), names(res)), drop = FALSE]
  } else {
    res
  }
}

#' Legacy RISE U Support Types Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_support_types()].
#' @param hub_id Optional integer scalar. Hub ID filter.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_get_support_types <- function(
  hub_id = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_get_support_types",
    package = "dauPortalTools",
    msg = "db_ruh_get_support_types() is deprecated; use db_ru_hubs_get_support_types() instead."
  )
  db_ru_hubs_get_support_types(hub_id = hub_id)
}

#' Legacy RISE U Support Type Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_insert_support_type()].
#' @param hub_id Integer scalar. Parent hub ID.
#' @param name Character scalar. Support type name.
#' @param description Optional character scalar. Description.
#' @param user_id Character or integer scalar. Creator identifier.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_add_support_type <- function(
  hub_id,
  name,
  description = NULL,
  user_id,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_insert_support_type",
    package = "dauPortalTools",
    msg = "db_ruh_add_support_type() is deprecated; use db_ru_hubs_insert_support_type() instead."
  )
  db_ru_hubs_insert_support_type(
    hub_id = hub_id,
    name = name,
    description = description,
    user_id = user_id
  )
}

#' Legacy RISE U Support Type Update (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_update_support_type()].
#' @param ruht_id Integer scalar. Support type ID.
#' @param name Character scalar. Updated name.
#' @param description Optional character scalar. Updated description.
#' @param user_id Character or integer scalar. Modifier identifier.
#' @export
db_ruh_update_support_type <- function(
  ruht_id,
  name,
  description = NULL,
  user_id
) {
  .Deprecated(
    new = "db_ru_hubs_update_support_type",
    package = "dauPortalTools",
    msg = "db_ruh_update_support_type() is deprecated; use db_ru_hubs_update_support_type() instead."
  )
  db_ru_hubs_update_support_type(
    ruht_id = ruht_id,
    name = name,
    description = description,
    user_id = user_id
  )
}

#' Legacy RISE U Hub Actions Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_actions()].
#' @param ruha_id Optional integer scalar. Action ID filter.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_get_actions <- function(
  ruha_id = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_get_actions",
    package = "dauPortalTools",
    msg = "db_ruh_get_actions() is deprecated; use db_ru_hubs_get_actions() instead."
  )
  db_ru_hubs_get_actions(ruha_id = ruha_id)
}

#' Legacy RISE U Hub Action Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_insert_action()].
#' @param hub_id Integer scalar. Parent hub ID.
#' @param ruht_id Integer scalar. Support type ID.
#' @param action_name Character scalar. Action name.
#' @param description Character scalar. Action description.
#' @param user_id Character or integer scalar. Creator identifier.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_add_action <- function(
  hub_id,
  ruht_id,
  action_name,
  description,
  user_id,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_insert_action",
    package = "dauPortalTools",
    msg = "db_ruh_add_action() is deprecated; use db_ru_hubs_insert_action() instead."
  )
  db_ru_hubs_insert_action(
    hub_id = hub_id,
    ruht_id = ruht_id,
    action_name = action_name,
    description = description,
    user_id = user_id
  )
}

#' Legacy RISE U Hub Action Update (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_update_action()].
#' @param ruha_id Integer scalar. Action ID.
#' @param hub_id Integer scalar. Parent hub ID.
#' @param ruht_id Integer scalar. Support type ID.
#' @param action_name Character scalar. Updated action name.
#' @param description Character scalar. Updated description.
#' @param user_id Character or integer scalar. Modifier identifier.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_update_action <- function(
  ruha_id,
  hub_id,
  ruht_id,
  action_name,
  description,
  user_id,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_update_action",
    package = "dauPortalTools",
    msg = "db_ruh_update_action() is deprecated; use db_ru_hubs_update_action() instead."
  )
  db_ru_hubs_update_action(
    ruha_id = ruha_id,
    hub_id = hub_id,
    ruht_id = ruht_id,
    action_name = action_name,
    description = description,
    user_id = user_id
  )
}

#' Legacy RISE U Hub Blueprint Field Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_insert_blueprint_field()].
#' @param ruht_id Integer scalar. Support type ID.
#' @param ruhsc_id Integer scalar. Sub-category ID.
#' @param field_name Character scalar. Field name.
#' @param description Character scalar. Field description.
#' @param rule_type Character scalar. Validation type.
#' @param is_required Integer or logical scalar. Required flag.
#' @param user_id Character or integer scalar. Creator identifier.
#' @export
db_ruh_add_blueprint_field <- function(
  ruht_id,
  ruhsc_id,
  field_name,
  description,
  rule_type,
  is_required,
  user_id
) {
  .Deprecated(
    new = "db_ru_hubs_insert_blueprint_field",
    package = "dauPortalTools",
    msg = "db_ruh_add_blueprint_field() is deprecated; use db_ru_hubs_insert_blueprint_field() instead."
  )
  db_ru_hubs_insert_blueprint_field(
    ruht_id = ruht_id,
    ruhsc_id = ruhsc_id,
    field_name = field_name,
    description = description,
    rule_type = rule_type,
    is_required = is_required,
    user_id = user_id
  )
}

#' Legacy RISE U Support Records Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_support_records()].
#' @param ruhsr_id Optional integer scalar. Support record ID.
#' @param hub_id Optional integer scalar. Hub ID.
#' @param entity_id Optional character or integer scalar. Entity ID.
#' @param entity_type Optional character scalar. Entity type.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_get_support_records <- function(
  ruhsr_id = NULL,
  hub_id = NULL,
  entity_id = NULL,
  entity_type = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_get_support_records",
    package = "dauPortalTools",
    msg = "db_ruh_get_support_records() is deprecated; use db_ru_hubs_get_support_records() instead."
  )
  db_ru_hubs_get_support_records(
    ruhsr_id = ruhsr_id,
    hub_id = hub_id,
    entity_id = entity_id,
    entity_type = entity_type
  )
}

#' Legacy RISE U Blank Support Record Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_insert_support_record()].
#' @param hub_id Integer scalar. Parent hub ID.
#' @param ruht_id Integer scalar. Support type ID.
#' @param entity_id Integer or character scalar. Target entity ID.
#' @param entity_type Character scalar. Entity category.
#' @param lead_school_id Optional integer scalar. Lead school ID.
#' @param user_id Character or integer scalar. Creator identifier.
#' @param date_start Date or character scalar. Start date.
#' @param comment Optional character scalar. Notes.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_add_blank_support_record <- function(
  hub_id,
  ruht_id,
  entity_id,
  entity_type,
  lead_school_id = NULL,
  user_id,
  date_start,
  comment = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_insert_support_record",
    package = "dauPortalTools",
    msg = "db_ruh_add_blank_support_record() is deprecated; use db_ru_hubs_insert_support_record() instead."
  )
  db_ru_hubs_insert_support_record(
    hub_id = hub_id,
    ruht_id = ruht_id,
    entity_id = entity_id,
    entity_type = entity_type,
    lead_school_id = lead_school_id,
    user_id = user_id,
    date_start = date_start,
    comment = comment
  )
}

#' Legacy RISE U Support Record Update (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_update_support_record()].
#' @param ruhsr_id Integer scalar. Support record ID.
#' @param hub_id Integer scalar. Parent hub ID.
#' @param ruht_id Integer scalar. Support type ID.
#' @param lead_school_id Optional integer scalar. Lead school ID.
#' @param date_active Date or character scalar. Start date.
#' @param date_ended Optional date or character scalar. End date.
#' @param is_active Integer or logical scalar. Active flag.
#' @param comment Optional character scalar. Notes.
#' @param user_id Character or integer scalar. Modifier identifier.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_update_support_record <- function(
  ruhsr_id,
  hub_id,
  ruht_id,
  lead_school_id = NULL,
  date_active,
  date_ended = NULL,
  is_active,
  comment = NULL,
  user_id,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_update_support_record",
    package = "dauPortalTools",
    msg = "db_ruh_update_support_record() is deprecated; use db_ru_hubs_update_support_record() instead."
  )
  db_ru_hubs_update_support_record(
    ruhsr_id = ruhsr_id,
    hub_id = hub_id,
    ruht_id = ruht_id,
    lead_school_id = lead_school_id,
    date_active = date_active,
    date_ended = date_ended,
    is_active = is_active,
    comment = comment,
    user_id = user_id
  )
}

#' Legacy RISE U Engaged Entity IDs Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_engaged_entity_ids()].
#' @param entity_type Character scalar. Entity category filter.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_get_engaged_entity_ids <- function(
  entity_type,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_get_engaged_entity_ids",
    package = "dauPortalTools",
    msg = "db_get_engaged_entity_ids() is deprecated; use db_ru_hubs_get_engaged_entity_ids() instead."
  )
  db_ru_hubs_get_engaged_entity_ids(entity_type = entity_type)
}

#' Legacy RISE U Support Schools Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_support_records()].
#' @param ruhs_id Optional integer scalar. Support record ID.
#' @param hub_id Optional integer scalar. Hub ID.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_get_support_schools <- function(
  ruhs_id = NULL,
  hub_id = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_get_support_records",
    package = "dauPortalTools",
    msg = "db_ruh_get_support_schools() is deprecated; use db_ru_hubs_get_support_records() instead."
  )
  res <- db_ru_hubs_get_support_records(
    ruhsr_id = ruhs_id,
    hub_id = hub_id,
    entity_type = "School"
  )
  if (is.data.frame(res) && nrow(res) > 0L) {
    names(res)[names(res) == "ruhsr_id"] <- "ruhs_id"
    names(res)[names(res) == "ruhsr_entity_id"] <- "ruhs_urn"
    names(res)[names(res) == "ruhsr_dateactive"] <- "ruhs_dateactive"
    names(res)[names(res) == "ruhsr_dateended"] <- "ruhs_dateended"
    names(res)[names(res) == "ruhsr_active"] <- "ruhs_active"
    names(res)[names(res) == "ruhsr_comment"] <- "ruhs_comment"
    names(res)[names(res) == "support_type_name"] <- "ruht_name"
  }
  res
}

#' Legacy RISE U Blank Support School Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_insert_support_record()].
#' @param hub_id Integer scalar. Parent hub ID.
#' @param ruht_id Integer scalar. Support type ID.
#' @param urn Integer or character scalar. School URN.
#' @param lead_school_id Optional integer scalar. Lead school ID.
#' @param user_id Character or integer scalar. Creator identifier.
#' @param date_start Date or character scalar. Start date.
#' @param comment Optional character scalar. Notes.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_add_blank_support_school <- function(
  hub_id,
  ruht_id,
  urn,
  lead_school_id = NULL,
  user_id,
  date_start,
  comment = NULL,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_insert_support_record",
    package = "dauPortalTools",
    msg = "db_ruh_add_blank_support_school() is deprecated; use db_ru_hubs_insert_support_record() instead."
  )
  db_ru_hubs_insert_support_record(
    hub_id = hub_id,
    ruht_id = ruht_id,
    entity_id = urn,
    entity_type = "School",
    lead_school_id = lead_school_id,
    user_id = user_id,
    date_start = date_start,
    comment = comment
  )
}

#' Legacy RISE U Support School Update (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_update_support_record()].
#' @param ruhs_id Integer scalar. Support record ID.
#' @param hub_id Integer scalar. Parent hub ID.
#' @param ruht_id Integer scalar. Support type ID.
#' @param lead_school_id Optional integer scalar. Lead school ID.
#' @param date_active Date or character scalar. Start date.
#' @param date_ended Optional date or character scalar. End date.
#' @param is_active Integer or logical scalar. Active flag.
#' @param comment Optional character scalar. Notes.
#' @param user_id Character or integer scalar. Modifier identifier.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ruh_update_support_school <- function(
  ruhs_id,
  hub_id,
  ruht_id,
  lead_school_id = NULL,
  date_active,
  date_ended = NULL,
  is_active,
  comment = NULL,
  user_id,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_hubs_update_support_record",
    package = "dauPortalTools",
    msg = "db_ruh_update_support_school() is deprecated; use db_ru_hubs_update_support_record() instead."
  )
  db_ru_hubs_update_support_record(
    ruhsr_id = ruhs_id,
    hub_id = hub_id,
    ruht_id = ruht_id,
    lead_school_id = lead_school_id,
    date_active = date_active,
    date_ended = date_ended,
    is_active = is_active,
    comment = comment,
    user_id = user_id
  )
}

#' Legacy RISE U Support School URNs Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_engaged_entity_ids()].
#' @param db_get_query Deprecated. Ignored.
#' @export
db_get_hub_support_urns <- function(db_get_query = utils_db_get_query) {
  .Deprecated(
    new = "db_ru_hubs_get_engaged_entity_ids",
    package = "dauPortalTools",
    msg = "db_get_hub_support_urns() is deprecated; use db_ru_hubs_get_engaged_entity_ids('School') instead."
  )
  res <- db_ru_hubs_get_engaged_entity_ids(entity_type = "School")
  if (is.data.frame(res)) {
    names(res)[names(res) == "ID"] <- "URN"
  }
  res
}

#' Legacy RISE U Lead Schools Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_schools()].
#' @export
select_ru_lead_schools_all <- function() {
  .Deprecated(
    new = "db_ru_hubs_get_lead_schools",
    package = "dauPortalTools",
    msg = "select_ru_lead_schools_all() is deprecated; use db_ru_hubs_get_lead_schools() instead."
  )
  db_ru_hubs_get_lead_schools()
}

#' Legacy RISE U Lead School by ID Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_schools()].
#' @param ruhl_id Integer scalar. Lead school ID.
#' @export
select_ru_lead_school_by_id <- function(ruhl_id) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_schools",
    package = "dauPortalTools",
    msg = "select_ru_lead_school_by_id() is deprecated; use db_ru_hubs_get_lead_schools(ruhl_id = ...) instead."
  )
  db_ru_hubs_get_lead_schools(ruhl_id = ruhl_id)
}

#' Legacy RISE U Lead Schools by Entity Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_schools()].
#' @param entity_type Character scalar. Entity type.
#' @param entity_id Character or numeric scalar. Entity ID.
#' @export
select_ru_lead_schools_by_entity <- function(entity_type, entity_id) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_schools",
    package = "dauPortalTools",
    msg = "select_ru_lead_schools_by_entity() is deprecated; use db_ru_hubs_get_lead_schools(entity_type = ..., entity_id = ...) instead."
  )
  db_ru_hubs_get_lead_schools(entity_type = entity_type, entity_id = entity_id)
}

#' Legacy RISE U Lead Schools by Hub Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_schools()].
#' @param ruhb_id Integer scalar. Hub ID.
#' @export
select_ru_lead_schools_by_hub <- function(ruhb_id) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_schools",
    package = "dauPortalTools",
    msg = "select_ru_lead_schools_by_hub() is deprecated; use db_ru_hubs_get_lead_schools(ruhb_id = ...) instead."
  )
  db_ru_hubs_get_lead_schools(ruhb_id = ruhb_id)
}

#' Legacy RISE U Lead Schools with Metrics Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_schools_with_metrics()].
#' @param hub_id Integer scalar. Hub ID.
#' @export
select_ru_lead_schools_by_hub_with_metrics <- function(hub_id) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_schools_with_metrics",
    package = "dauPortalTools",
    msg = "select_ru_lead_schools_by_hub_with_metrics() is deprecated; use db_ru_hubs_get_lead_schools_with_metrics() instead."
  )
  db_ru_hubs_get_lead_schools_with_metrics(hub_id = hub_id)
}

#' Legacy RISE U Lead Schools with Hub Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_schools_with_hub()].
#' @param entity_type Character scalar. Entity type.
#' @param entity_id Character or numeric scalar. Entity ID.
#' @export
select_ru_lead_schools_by_entity_with_hub <- function(entity_type, entity_id) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_schools_with_hub",
    package = "dauPortalTools",
    msg = "select_ru_lead_schools_by_entity_with_hub() is deprecated; use db_ru_hubs_get_lead_schools_with_hub() instead."
  )
  db_ru_hubs_get_lead_schools_with_hub(
    entity_type = entity_type,
    entity_id = entity_id
  )
}

#' Legacy RISE U Lead School Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_insert_lead_school()].
#' @param ruhl_entity_type Character scalar. Entity type.
#' @param ruhl_entity_id Character or numeric scalar. Entity ID.
#' @param ruhb_id Optional integer scalar. Hub ID.
#' @param ruhl_dateactive Date or character scalar. Active start date.
#' @param ruhl_dateended Optional date or character scalar. End date.
#' @param ruhl_active Logical scalar. Active flag.
#' @param ruhl_comment Optional character scalar. Notes.
#' @param created_by Character or integer scalar. Creator identifier.
#' @export
create_ru_lead_school <- function(
  ruhl_entity_type,
  ruhl_entity_id,
  ruhb_id = NULL,
  ruhl_dateactive = Sys.Date(),
  ruhl_dateended = NULL,
  ruhl_active = TRUE,
  ruhl_comment = NULL,
  created_by = 1L
) {
  .Deprecated(
    new = "db_ru_hubs_insert_lead_school",
    package = "dauPortalTools",
    msg = "create_ru_lead_school() is deprecated; use db_ru_hubs_insert_lead_school() instead."
  )
  db_ru_hubs_insert_lead_school(
    ruhl_entity_type = ruhl_entity_type,
    ruhl_entity_id = ruhl_entity_id,
    ruhb_id = ruhb_id,
    ruhl_dateactive = ruhl_dateactive,
    ruhl_dateended = ruhl_dateended,
    ruhl_active = ruhl_active,
    ruhl_comment = ruhl_comment,
    created_by = created_by
  )
}

#' Legacy RISE U Lead School Update (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_update_lead_school()].
#' @param ruhl_id Integer scalar. Lead school ID.
#' @param ruhl_entity_type Optional character scalar. Entity type.
#' @param ruhl_entity_id Optional character scalar. Entity ID.
#' @param ruhb_id Optional integer scalar. Hub ID.
#' @param ruhl_dateactive Optional date or character scalar. Active start date.
#' @param ruhl_dateended Optional date or character scalar. End date.
#' @param ruhl_active Optional logical scalar. Active flag.
#' @param ruhl_comment Optional character scalar. Notes.
#' @param modified_by Character scalar. Modifier identifier.
#' @export
update_ru_lead_school <- function(
  ruhl_id,
  ruhl_entity_type = NULL,
  ruhl_entity_id = NULL,
  ruhb_id = NULL,
  ruhl_dateactive = NULL,
  ruhl_dateended = NULL,
  ruhl_active = NULL,
  ruhl_comment = NULL,
  modified_by = Sys.getenv("USERNAME", "SYSTEM")
) {
  .Deprecated(
    new = "db_ru_hubs_update_lead_school",
    package = "dauPortalTools",
    msg = "update_ru_lead_school() is deprecated; use db_ru_hubs_update_lead_school() instead."
  )
  db_ru_hubs_update_lead_school(
    ruhl_id = ruhl_id,
    ruhl_entity_type = ruhl_entity_type,
    ruhl_entity_id = ruhl_entity_id,
    ruhb_id = ruhb_id,
    ruhl_dateactive = ruhl_dateactive,
    ruhl_dateended = ruhl_dateended,
    ruhl_active = ruhl_active,
    ruhl_comment = ruhl_comment,
    modified_by = modified_by
  )
}

#' Legacy RISE U Lead School Deactivate (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_deactivate_lead_school()].
#' @param ruhl_id Integer scalar. Lead school ID.
#' @param modified_by Character scalar. Modifier identifier.
#' @export
deactivate_ru_lead_school <- function(
  ruhl_id,
  modified_by = Sys.getenv("USERNAME", "SYSTEM")
) {
  .Deprecated(
    new = "db_ru_hubs_deactivate_lead_school",
    package = "dauPortalTools",
    msg = "deactivate_ru_lead_school() is deprecated; use db_ru_hubs_deactivate_lead_school() instead."
  )
  db_ru_hubs_deactivate_lead_school(
    ruhl_id = ruhl_id,
    modified_by = modified_by
  )
}

#' Legacy RISE U Lead School Delete (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_delete_lead_school()].
#' @param ruhl_id Integer scalar. Lead school ID.
#' @export
delete_ru_lead_school <- function(ruhl_id) {
  .Deprecated(
    new = "db_ru_hubs_delete_lead_school",
    package = "dauPortalTools",
    msg = "delete_ru_lead_school() is deprecated; use db_ru_hubs_delete_lead_school() instead."
  )
  db_ru_hubs_delete_lead_school(ruhl_id = ruhl_id)
}

#' Legacy RISE U Lead Allocations Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_allocations()].
#' @export
select_ru_lead_allocations_all <- function() {
  .Deprecated(
    new = "db_ru_hubs_get_lead_allocations",
    package = "dauPortalTools",
    msg = "select_ru_lead_allocations_all() is deprecated; use db_ru_hubs_get_lead_allocations() instead."
  )
  db_ru_hubs_get_lead_allocations()
}

#' Legacy RISE U Lead Allocation by ID Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_allocations()].
#' @param rula_id Integer scalar. Allocation ID.
#' @export
select_ru_lead_allocation_by_id <- function(rula_id) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_allocations",
    package = "dauPortalTools",
    msg = "select_ru_lead_allocation_by_id() is deprecated; use db_ru_hubs_get_lead_allocations(rula_id = ...) instead."
  )
  db_ru_hubs_get_lead_allocations(rula_id = rula_id)
}

#' Legacy RISE U Lead Allocations by Lead Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_allocations()].
#' @param ruhl_id Integer scalar. Lead school ID.
#' @export
select_ru_lead_allocations_by_lead <- function(ruhl_id) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_allocations",
    package = "dauPortalTools",
    msg = "select_ru_lead_allocations_by_lead() is deprecated; use db_ru_hubs_get_lead_allocations(ruhl_id = ...) instead."
  )
  db_ru_hubs_get_lead_allocations(ruhl_id = ruhl_id)
}

#' Legacy RISE U Lead Allocations by Source Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_allocations()].
#' @param source_type Character scalar (`"HUB"` or `"EVENT"`).
#' @param source_id Integer scalar. Hub or event ID.
#' @export
select_ru_lead_allocations_by_source <- function(source_type, source_id) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_allocations",
    package = "dauPortalTools",
    msg = "select_ru_lead_allocations_by_source() is deprecated; use db_ru_hubs_get_lead_allocations(source_type = ..., source_id = ...) instead."
  )
  db_ru_hubs_get_lead_allocations(
    source_type = source_type,
    source_id = source_id
  )
}

#' Legacy RISE U Lead Allocations with School Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_allocations_with_school()].
#' @param source_type Character scalar (`"HUB"` or `"EVENT"`).
#' @param source_id Integer scalar. Hub or event ID.
#' @export
select_ru_lead_allocations_with_school_by_source <- function(
  source_type,
  source_id
) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_allocations_with_school",
    package = "dauPortalTools",
    msg = "select_ru_lead_allocations_with_school_by_source() is deprecated; use db_ru_hubs_get_lead_allocations_with_school() instead."
  )
  db_ru_hubs_get_lead_allocations_with_school(
    source_type = source_type,
    source_id = source_id
  )
}

#' Legacy RISE U Lead Allocations with Targets Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_lead_allocations_with_targets()].
#' @param ruhl_id Integer scalar. Lead school ID.
#' @export
select_ru_lead_allocations_by_lead_with_targets <- function(ruhl_id) {
  .Deprecated(
    new = "db_ru_hubs_get_lead_allocations_with_targets",
    package = "dauPortalTools",
    msg = "select_ru_lead_allocations_by_lead_with_targets() is deprecated; use db_ru_hubs_get_lead_allocations_with_targets() instead."
  )
  db_ru_hubs_get_lead_allocations_with_targets(ruhl_id = ruhl_id)
}

#' Legacy RISE U Event Lead Providers Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_get_event_lead_providers()].
#' @param ruevt_id Integer scalar. Event type ID.
#' @export
select_ru_event_lead_providers_by_type <- function(ruevt_id) {
  .Deprecated(
    new = "db_ru_hubs_get_event_lead_providers",
    package = "dauPortalTools",
    msg = "select_ru_event_lead_providers_by_type() is deprecated; use db_ru_hubs_get_event_lead_providers() instead."
  )
  db_ru_hubs_get_event_lead_providers(ruevt_id = ruevt_id)
}

#' Legacy RISE U Lead Allocation Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_insert_lead_allocation()].
#' @param ruhl_id Integer scalar. Lead school ID.
#' @param support_source_type Character scalar (`"HUB"` or `"EVENT"`).
#' @param support_source_id Integer scalar. Hub or event ID.
#' @param rula_dateactive Date or character scalar. Start date.
#' @param rula_dateended Optional date or character scalar. End date.
#' @param rula_active Logical scalar. Active flag.
#' @param rula_comment Optional character scalar. Notes.
#' @param created_by Optional character or integer scalar. Creator identifier.
#' @export
create_ru_lead_allocation <- function(
  ruhl_id,
  support_source_type,
  support_source_id,
  rula_dateactive = Sys.Date(),
  rula_dateended = NULL,
  rula_active = TRUE,
  rula_comment = NULL,
  created_by = NULL
) {
  .Deprecated(
    new = "db_ru_hubs_insert_lead_allocation",
    package = "dauPortalTools",
    msg = "create_ru_lead_allocation() is deprecated; use db_ru_hubs_insert_lead_allocation() instead."
  )
  db_ru_hubs_insert_lead_allocation(
    ruhl_id = ruhl_id,
    support_source_type = support_source_type,
    support_source_id = support_source_id,
    rula_dateactive = rula_dateactive,
    rula_dateended = rula_dateended,
    rula_active = rula_active,
    rula_comment = rula_comment,
    created_by = created_by
  )
}

#' Legacy RISE U Lead Allocation Update (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_update_lead_allocation()].
#' @param rula_id Integer scalar. Allocation ID.
#' @param ruhl_id Optional integer scalar. Lead school ID.
#' @param support_source_type Optional character scalar (`"HUB"` or `"EVENT"`).
#' @param support_source_id Optional integer scalar. Hub or event ID.
#' @param rula_dateactive Optional date or character scalar. Start date.
#' @param rula_dateended Optional date or character scalar. End date.
#' @param rula_active Optional logical scalar. Active flag.
#' @param rula_comment Optional character scalar. Notes.
#' @param modified_by Optional character or integer scalar. Modifier identifier.
#' @export
update_ru_lead_allocation <- function(
  rula_id,
  ruhl_id = NULL,
  support_source_type = NULL,
  support_source_id = NULL,
  rula_dateactive = NULL,
  rula_dateended = NULL,
  rula_active = NULL,
  rula_comment = NULL,
  modified_by = NULL
) {
  .Deprecated(
    new = "db_ru_hubs_update_lead_allocation",
    package = "dauPortalTools",
    msg = "update_ru_lead_allocation() is deprecated; use db_ru_hubs_update_lead_allocation() instead."
  )
  db_ru_hubs_update_lead_allocation(
    rula_id = rula_id,
    ruhl_id = ruhl_id,
    support_source_type = support_source_type,
    support_source_id = support_source_id,
    rula_dateactive = rula_dateactive,
    rula_dateended = rula_dateended,
    rula_active = rula_active,
    rula_comment = rula_comment,
    modified_by = modified_by
  )
}

#' Legacy RISE U Lead Allocation Deactivate (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_deactivate_lead_allocation()].
#' @param rula_id Integer scalar. Allocation ID.
#' @param user_id Character or integer scalar. Modifier identifier.
#' @export
deactivate_ru_lead_allocation <- function(rula_id, user_id) {
  .Deprecated(
    new = "db_ru_hubs_deactivate_lead_allocation",
    package = "dauPortalTools",
    msg = "deactivate_ru_lead_allocation() is deprecated; use db_ru_hubs_deactivate_lead_allocation() instead."
  )
  db_ru_hubs_deactivate_lead_allocation(
    rula_id = rula_id,
    modified_by = user_id
  )
}

#' Legacy RISE U Lead Allocation Delete (Deprecated)
#' @description Deprecated wrapper for [db_ru_hubs_delete_lead_allocation()].
#' @param rula_id Integer scalar. Allocation ID.
#' @export
delete_ru_lead_allocation <- function(rula_id) {
  .Deprecated(
    new = "db_ru_hubs_delete_lead_allocation",
    package = "dauPortalTools",
    msg = "delete_ru_lead_allocation() is deprecated; use db_ru_hubs_delete_lead_allocation() instead."
  )
  db_ru_hubs_delete_lead_allocation(rula_id = rula_id)
}

# ------------------------------------------------------------------------------
# Legacy RISE U Support & Follow Functions (Migrated to R/db-ru_support.R)
# ------------------------------------------------------------------------------

#' Legacy RISE U Search Entities Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_get_search_entities()].
#' @param selected_type Character scalar. Entity type.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ru_get_search_entities <- function(
  selected_type,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_support_get_search_entities",
    package = "dauPortalTools",
    msg = "db_ru_get_search_entities() is deprecated; use db_ru_support_get_search_entities() instead."
  )
  db_ru_support_get_search_entities(selected_type = selected_type)
}

#' Legacy Search Entities Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_get_search_entities()].
#' @param selected_type Character scalar. Entity type.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_get_search_entities <- function(
  selected_type,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_support_get_search_entities",
    package = "dauPortalTools",
    msg = "db_get_search_entities() is deprecated; use db_ru_support_get_search_entities() instead."
  )
  db_ru_support_get_search_entities(selected_type = selected_type)
}

#' Legacy RISE U Key Label Resolver (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_resolve_key_label()].
#' @param selected_type Character scalar. Entity type.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_ru_resolve_entity_key_label <- function(
  selected_type,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_support_resolve_key_label",
    package = "dauPortalTools",
    msg = "db_ru_resolve_entity_key_label() is deprecated; use db_ru_support_resolve_key_label() instead."
  )
  db_ru_support_resolve_key_label(selected_type = selected_type)
}

#' Legacy Entity Key Label Resolver (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_resolve_key_label()].
#' @param selected_type Character scalar. Entity type.
#' @param db_get_query Deprecated. Ignored.
#' @export
db_resolve_entity_key_label <- function(
  selected_type,
  db_get_query = utils_db_get_query
) {
  .Deprecated(
    new = "db_ru_support_resolve_key_label",
    package = "dauPortalTools",
    msg = "db_resolve_entity_key_label() is deprecated; use db_ru_support_resolve_key_label() instead."
  )
  db_ru_support_resolve_key_label(selected_type = selected_type)
}

#' Legacy School List Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_get_search_entities()].
#' @param db_get_query Deprecated. Ignored.
#' @export
db_get_school_list <- function(db_get_query = utils_db_get_query) {
  .Deprecated(
    new = "db_ru_support_get_search_entities",
    package = "dauPortalTools",
    msg = "db_get_school_list() is deprecated; use db_ru_support_get_search_entities('School') instead."
  )
  db_ru_support_get_search_entities(selected_type = "School")
}

#' Legacy RISE U Regional Summary Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_get_regional_summary()].
#' @param schema Character scalar. Target RISE schema name.
#' @export
db_ru_get_regional_summary <- function(
  schema = utils_resolve_schema("db_schema_01r")
) {
  .Deprecated(
    new = "db_ru_support_get_regional_summary",
    package = "dauPortalTools",
    msg = "db_ru_get_regional_summary() is deprecated; use db_ru_support_get_regional_summary() instead."
  )
  db_ru_support_get_regional_summary(schema = schema)
}

#' Legacy RISE U Follow Insert (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_insert_follow()].
#' @param ru_type Character scalar (`"HUB"` or `"EVENT"`).
#' @param ru_id Integer scalar. Target record ID.
#' @param user_id Integer scalar. User ID.
#' @param conn Deprecated. Ignored.
#' @param conn_name Character scalar. Connection alias.
#' @export
db_ru_follow_add <- function(
  ru_type,
  ru_id,
  user_id,
  conn = NULL,
  conn_name = "dit"
) {
  .Deprecated(
    new = "db_ru_support_insert_follow",
    package = "dauPortalTools",
    msg = "db_ru_follow_add() is deprecated; use db_ru_support_insert_follow() instead."
  )
  db_ru_support_insert_follow(
    ru_type = ru_type,
    ru_id = ru_id,
    user_id = user_id,
    conn_name = conn_name
  )
}

#' Legacy RISE U Follow Remove (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_delete_follow()].
#' @param ru_type Optional character scalar (`"HUB"` or `"EVENT"`).
#' @param ru_id Optional integer scalar. Target record ID.
#' @param user_id Optional integer scalar. User ID.
#' @param ru_follow_id Optional integer scalar. Follow record ID.
#' @param conn Deprecated. Ignored.
#' @param conn_name Character scalar. Connection alias.
#' @export
db_ru_follow_remove <- function(
  ru_type = NULL,
  ru_id = NULL,
  user_id = NULL,
  ru_follow_id = NULL,
  conn = NULL,
  conn_name = "dit"
) {
  .Deprecated(
    new = "db_ru_support_delete_follow",
    package = "dauPortalTools",
    msg = "db_ru_follow_remove() is deprecated; use db_ru_support_delete_follow() instead."
  )
  db_ru_support_delete_follow(
    ru_type = ru_type,
    ru_id = ru_id,
    user_id = user_id,
    ru_follow_id = ru_follow_id,
    conn_name = conn_name
  )
}

#' Legacy RISE U User Follows Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_get_user_follows()].
#' @param user_id Integer scalar. User ID.
#' @param ru_type Optional character scalar (`"HUB"` or `"EVENT"`).
#' @param conn Deprecated. Ignored.
#' @param conn_name Character scalar. Connection alias.
#' @export
db_ru_follow_get_user <- function(
  user_id,
  ru_type = NULL,
  conn = NULL,
  conn_name = "dit"
) {
  .Deprecated(
    new = "db_ru_support_get_user_follows",
    package = "dauPortalTools",
    msg = "db_ru_follow_get_user() is deprecated; use db_ru_support_get_user_follows() instead."
  )
  db_ru_support_get_user_follows(
    user_id = user_id,
    ru_type = ru_type,
    conn_name = conn_name
  )
}

#' Legacy RISE U Record Follows Query (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_get_record_follows()].
#' @param ru_type Character scalar (`"HUB"` or `"EVENT"`).
#' @param ru_id Integer scalar. Target record ID.
#' @param conn Deprecated. Ignored.
#' @param conn_name Character scalar. Connection alias.
#' @export
db_ru_follow_get_record <- function(
  ru_type,
  ru_id,
  conn = NULL,
  conn_name = "dit"
) {
  .Deprecated(
    new = "db_ru_support_get_record_follows",
    package = "dauPortalTools",
    msg = "db_ru_follow_get_record() is deprecated; use db_ru_support_get_record_follows() instead."
  )
  db_ru_support_get_record_follows(
    ru_type = ru_type,
    ru_id = ru_id,
    conn_name = conn_name
  )
}

#' Legacy RISE U Is Following Check (Deprecated)
#' @description Deprecated wrapper for [db_ru_support_is_following()].
#' @param ru_type Character scalar (`"HUB"` or `"EVENT"`).
#' @param ru_id Integer scalar. Target record ID.
#' @param user_id Integer scalar. User ID.
#' @param conn Deprecated. Ignored.
#' @param conn_name Character scalar. Connection alias.
#' @export
db_ru_follow_is_following <- function(
  ru_type,
  ru_id,
  user_id,
  conn = NULL,
  conn_name = "dit"
) {
  .Deprecated(
    new = "db_ru_support_is_following",
    package = "dauPortalTools",
    msg = "db_ru_follow_is_following() is deprecated; use db_ru_support_is_following() instead."
  )
  db_ru_support_is_following(
    ru_type = ru_type,
    ru_id = ru_id,
    user_id = user_id,
    conn_name = conn_name
  )
}

# ------------------------------------------------------------------------------
# Legacy Ofsted Weekly Functions (Migrated to R/db-ofsted_weekly.R)
# ------------------------------------------------------------------------------

#' Legacy Ofsted Weekly Record Query (Deprecated)
#' @description Deprecated wrapper for [db_ofsted_weekly_get_record()].
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar.
#' @export
db_ow_get_record <- function(urn, publication_date = NULL) {
  .Deprecated(
    new = "db_ofsted_weekly_get_record",
    package = "dauPortalTools",
    msg = "db_ow_get_record() is deprecated; use db_ofsted_weekly_get_record() instead."
  )
  db_ofsted_weekly_get_record(
    urn = urn,
    publication_date = publication_date
  ) %||%
    data.frame()
}

#' Legacy Latest Ofsted Inspection Query (Deprecated)
#' @description Deprecated wrapper for [db_ofsted_weekly_get_record()].
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar.
#' @export
db_get_latest_ofsted_inspection <- function(urn, publication_date = NULL) {
  .Deprecated(
    new = "db_ofsted_weekly_get_record",
    package = "dauPortalTools",
    msg = "db_get_latest_ofsted_inspection() is deprecated; use db_ofsted_weekly_get_record() instead."
  )
  db_ofsted_weekly_get_record(
    urn = urn,
    publication_date = publication_date
  ) %||%
    data.frame()
}

#' Legacy Ofsted SHJ Inspection Query (Deprecated)
#' @description Deprecated wrapper for [db_ofsted_weekly_get_shj_inspection()].
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar.
#' @export
db_get_ofsted_shj_inspection <- function(urn, publication_date = NULL) {
  .Deprecated(
    new = "db_ofsted_weekly_get_shj_inspection",
    package = "dauPortalTools",
    msg = "db_get_ofsted_shj_inspection() is deprecated; use db_ofsted_weekly_get_shj_inspection() instead."
  )
  db_ofsted_weekly_get_shj_inspection(
    urn = urn,
    publication_date = publication_date
  ) %||%
    data.frame()
}

#' Legacy Ofsted SJ Inspection Query (Deprecated)
#' @description Deprecated wrapper for [db_ofsted_weekly_get_sj_inspection()].
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar.
#' @export
db_get_ofsted_sj_inspection <- function(urn, publication_date = NULL) {
  .Deprecated(
    new = "db_ofsted_weekly_get_sj_inspection",
    package = "dauPortalTools",
    msg = "db_get_ofsted_sj_inspection() is deprecated; use db_ofsted_weekly_get_sj_inspection() instead."
  )
  db_ofsted_weekly_get_sj_inspection(
    urn = urn,
    publication_date = publication_date
  ) %||%
    data.frame()
}

# ------------------------------------------------------------------------------
# Legacy Warning Notice Functions (Migrated to R/db-warning_notice.R)
# ------------------------------------------------------------------------------

#' Legacy All Notices Query (Deprecated)
#' @description Deprecated wrapper for [db_wn_get_all()].
#' @export
db_get_all_notices <- function() {
  .Deprecated(
    new = "db_wn_get_all",
    package = "dauPortalTools",
    msg = "db_get_all_notices() is deprecated; use db_wn_get_all() instead."
  )
  db_wn_get_all()
}

#' Legacy Master Warning Notices Query (Deprecated)
#' @description Deprecated wrapper for [db_wn_get_all()].
#' @export
db_wn_get_master_records <- function() {
  .Deprecated(
    new = "db_wn_get_all",
    package = "dauPortalTools",
    msg = "db_wn_get_master_records() is deprecated; use db_wn_get_all() instead."
  )
  db_wn_get_all()
}

#' Legacy Strategic Authority Warning Notices Query (Deprecated)
#' @description Deprecated wrapper for [db_wn_get_all()].
#' @param conn_name Character scalar. Connection alias.
#' @export
db_wn_get_strategic_authority_data <- function(conn_name = "dit") {
  .Deprecated(
    new = "db_wn_get_all",
    package = "dauPortalTools",
    msg = "db_wn_get_strategic_authority_data() is deprecated; use db_wn_get_all() instead."
  )
  db_wn_get_all(conn_name = conn_name) %||% data.frame()
}

#' Legacy Warning Notice Insert (Deprecated)
#' @description Deprecated wrapper for [db_wn_insert_notice()].
#' @param notice_data Named list or row of notice attributes.
#' @export
db_insert_notice <- function(notice_data) {
  .Deprecated(
    new = "db_wn_insert_notice",
    package = "dauPortalTools",
    msg = "db_insert_notice() is deprecated; use db_wn_insert_notice() instead."
  )
  if (is.null(notice_data)) {
    return(0L)
  }
  school_row <- data.frame(
    urn = notice_data$urn %||% NA_integer_,
    school_name = notice_data$school_name %||% NA_character_,
    trust_ref = notice_data$trust_ref %||% NA_character_,
    trust_name = notice_data$trust_name %||% NA_character_,
    stringsAsFactors = FALSE
  )
  out <- db_wn_insert_notice(
    school_row = school_row,
    wn_type_id = notice_data$type_of_notice_id %||% notice_data$wn_type_id,
    wn_status_id = notice_data$twn_status_id %||% notice_data$wn_status_id,
    delivery_officer_id = notice_data$delivery_officer_id %||% NA_integer_,
    first_pub_date = notice_data$first_published_date %||% NULL,
    user_id = notice_data$created_by %||% 1L
  )
  if (isTRUE(out$ok)) 1L else 0L
}

#' Legacy Manual Warning Notice Insert (Deprecated)
#' @description Deprecated wrapper for [db_wn_insert_notice()].
#' @param school_row Single-row `data.frame` of school metadata.
#' @param wn_type_id Integer scalar. Notice type ID.
#' @param wn_status_id Integer scalar. Notice status ID.
#' @param delivery_officer_id Integer scalar or `NA`. Delivery officer user ID.
#' @param first_pub_date Optional `Date` or character scalar.
#' @param user_id Integer scalar. Creator user ID.
#' @export
db_wn_insert_manual_notice <- function(
  school_row,
  wn_type_id,
  wn_status_id,
  delivery_officer_id = NA_integer_,
  first_pub_date = NULL,
  user_id
) {
  .Deprecated(
    new = "db_wn_insert_notice",
    package = "dauPortalTools",
    msg = "db_wn_insert_manual_notice() is deprecated; use db_wn_insert_notice() instead."
  )
  db_wn_insert_notice(
    school_row = school_row,
    wn_type_id = wn_type_id,
    wn_status_id = wn_status_id,
    delivery_officer_id = delivery_officer_id,
    first_pub_date = first_pub_date,
    user_id = user_id
  )
}

#' Legacy Warning Notice Update (Deprecated)
#' @description Deprecated wrapper for [db_wn_update_notice()].
#' @param twn_id Integer scalar. Notice ID.
#' @param update_data Named list or row of updated fields.
#' @export
db_update_notice <- function(twn_id, update_data) {
  .Deprecated(
    new = "db_wn_update_notice",
    package = "dauPortalTools",
    msg = "db_update_notice() is deprecated; use db_wn_update_notice() instead."
  )
  db_wn_update_notice(wn_id = twn_id, update_data = update_data)
}

#' Legacy Scraped Posts Query (Deprecated)
#' @description Deprecated wrapper for [db_wn_get_scraped_posts()].
#' @param twn_id Optional integer scalar. Notice ID filter.
#' @export
db_get_scraped_posts <- function(twn_id = NULL) {
  .Deprecated(
    new = "db_wn_get_scraped_posts",
    package = "dauPortalTools",
    msg = "db_get_scraped_posts() is deprecated; use db_wn_get_scraped_posts() instead."
  )
  db_wn_get_scraped_posts(twn_id = twn_id)
}

#' Legacy Scraped Post Insert (Deprecated)
#' @description Deprecated wrapper for [db_wn_insert_scraped_post()].
#' @param post_data Named list or row of scraped post fields.
#' @export
db_insert_scraped_post <- function(post_data) {
  .Deprecated(
    new = "db_wn_insert_scraped_post",
    package = "dauPortalTools",
    msg = "db_insert_scraped_post() is deprecated; use db_wn_insert_scraped_post() instead."
  )
  db_wn_insert_scraped_post(post_data = post_data)
}

#' Legacy Scraped Post Update (Deprecated)
#' @description Deprecated wrapper for [db_wn_update_scraped_post()].
#' @param post_twn_id Integer scalar. Scraped post ID.
#' @param update_data Named list or row containing `last_scraped_post`.
#' @export
db_update_scraped_post <- function(post_twn_id, update_data) {
  .Deprecated(
    new = "db_wn_update_scraped_post",
    package = "dauPortalTools",
    msg = "db_update_scraped_post() is deprecated; use db_wn_update_scraped_post() instead."
  )
  db_wn_update_scraped_post(
    post_twn_id = post_twn_id,
    update_data = update_data
  )
}

#' Legacy Scraped Post Master Link (Deprecated)
#' @description Deprecated wrapper for [db_wn_link_post_to_master()].
#' @param post_twn_id Integer scalar. Scraped post ID.
#' @param twn_id Integer scalar. Master notice ID.
#' @export
db_link_post_to_master <- function(post_twn_id, twn_id) {
  .Deprecated(
    new = "db_wn_link_post_to_master",
    package = "dauPortalTools",
    msg = "db_link_post_to_master() is deprecated; use db_wn_link_post_to_master() instead."
  )
  db_wn_link_post_to_master(post_twn_id = post_twn_id, twn_id = twn_id)
}

#' Legacy Warning Notice Status Config Query (Deprecated)
#' @description Deprecated wrapper for [db_wn_get_status_config()].
#' @export
db_get_status_config <- function() {
  .Deprecated(
    new = "db_wn_get_status_config",
    package = "dauPortalTools",
    msg = "db_get_status_config() is deprecated; use db_wn_get_status_config() instead."
  )
  db_wn_get_status_config()
}

#' Legacy Warning Notice Type Config Query (Deprecated)
#' @description Deprecated wrapper for [db_wn_get_type_config()].
#' @export
db_get_type_config <- function() {
  .Deprecated(
    new = "db_wn_get_type_config",
    package = "dauPortalTools",
    msg = "db_get_type_config() is deprecated; use db_wn_get_type_config() instead."
  )
  db_wn_get_type_config()
}

#' Legacy Warning Notice Date Config Query (Deprecated)
#' @description Deprecated wrapper for [db_wn_get_date_config()].
#' @export
db_get_date_config <- function() {
  .Deprecated(
    new = "db_wn_get_date_config",
    package = "dauPortalTools",
    msg = "db_get_date_config() is deprecated; use db_wn_get_date_config() instead."
  )
  db_wn_get_date_config()
}

#' Legacy Warning Notice Generic Config Table Query (Deprecated)
#' @description Deprecated wrapper dispatching to [db_wn_get_status_config()],
#'   [db_wn_get_type_config()], or [db_wn_get_date_config()].
#' @param table_name Character scalar (`"wn_conf_status"`, `"wn_conf_type"`, or `"wn_conf_date"`).
#' @export
db_wn_get_config_table <- function(table_name) {
  .Deprecated(
    new = "db_wn_get_status_config",
    package = "dauPortalTools",
    msg = "db_wn_get_config_table() is deprecated; use db_wn_get_status_config(), db_wn_get_type_config(), or db_wn_get_date_config() instead."
  )
  switch(
    as.character(table_name),
    "wn_conf_status" = db_wn_get_status_config(),
    "wn_conf_type" = db_wn_get_type_config(),
    "wn_conf_date" = db_wn_get_date_config(),
    NULL
  )
}

#' Legacy Warning Notice Status Config Insert (Deprecated)
#' @description Deprecated wrapper for [db_wn_upsert_status_config()].
#' @param status_data Named list containing status fields.
#' @export
db_insert_status_config <- function(status_data) {
  .Deprecated(
    new = "db_wn_upsert_status_config",
    package = "dauPortalTools",
    msg = "db_insert_status_config() is deprecated; use db_wn_upsert_status_config() instead."
  )
  db_wn_upsert_status_config(
    record_id = NULL,
    name = status_data$twn_status_name,
    desc = status_data$twn_status_desc,
    is_active = status_data$is_active %||% TRUE,
    user_id = status_data$created_by
  )
}

#' Legacy Warning Notice Status Config Update (Deprecated)
#' @description Deprecated wrapper for [db_wn_upsert_status_config()].
#' @param status_id Integer scalar. Status ID.
#' @param update_data Named list containing updated status fields.
#' @export
db_update_status_config <- function(status_id, update_data) {
  .Deprecated(
    new = "db_wn_upsert_status_config",
    package = "dauPortalTools",
    msg = "db_update_status_config() is deprecated; use db_wn_upsert_status_config() instead."
  )
  db_wn_upsert_status_config(
    record_id = status_id,
    name = update_data$twn_status_name,
    desc = update_data$twn_status_desc,
    is_active = update_data$is_active %||% TRUE,
    user_id = update_data$updated_by
  )
}

#' Legacy Warning Notice Type Config Insert (Deprecated)
#' @description Deprecated wrapper for [db_wn_upsert_type_config()].
#' @param type_data Named list containing notice type fields.
#' @export
db_insert_type_config <- function(type_data) {
  .Deprecated(
    new = "db_wn_upsert_type_config",
    package = "dauPortalTools",
    msg = "db_insert_type_config() is deprecated; use db_wn_upsert_type_config() instead."
  )
  db_wn_upsert_type_config(
    record_id = NULL,
    name = type_data$twn_type_name,
    desc = type_data$twn_type_desc,
    web_header = type_data$web_section %||% NULL,
    is_active = type_data$is_active %||% TRUE,
    user_id = type_data$created_by
  )
}

#' Legacy Warning Notice Type Config Update (Deprecated)
#' @description Deprecated wrapper for [db_wn_upsert_type_config()].
#' @param type_id Integer scalar. Notice type ID.
#' @param update_data Named list containing updated notice type fields.
#' @export
db_update_type_config <- function(type_id, update_data) {
  .Deprecated(
    new = "db_wn_upsert_type_config",
    package = "dauPortalTools",
    msg = "db_update_type_config() is deprecated; use db_wn_upsert_type_config() instead."
  )
  db_wn_upsert_type_config(
    record_id = type_id,
    name = update_data$twn_type_name,
    desc = update_data$twn_type_desc,
    web_header = update_data$web_section %||% NULL,
    is_active = update_data$is_active %||% TRUE,
    user_id = update_data$updated_by
  )
}

#' Legacy Warning Notice Date Config Insert (Deprecated)
#' @description Deprecated wrapper for [db_wn_upsert_date_config()].
#' @param config_data Named list containing date config fields.
#' @export
db_insert_date_config <- function(config_data) {
  .Deprecated(
    new = "db_wn_upsert_date_config",
    package = "dauPortalTools",
    msg = "db_insert_date_config() is deprecated; use db_wn_upsert_date_config() instead."
  )
  db_wn_upsert_date_config(
    record_id = NULL,
    name = config_data$twn_date_name,
    desc = config_data$twn_date_desc,
    is_active = config_data$is_active %||% TRUE,
    user_id = config_data$created_by
  )
}

#' Legacy Warning Notice Date Config Update (Deprecated)
#' @description Deprecated wrapper for [db_wn_upsert_date_config()].
#' @param date_config_id Integer scalar. Date config ID.
#' @param update_data Named list containing updated date config fields.
#' @export
db_update_date_config <- function(date_config_id, update_data) {
  .Deprecated(
    new = "db_wn_upsert_date_config",
    package = "dauPortalTools",
    msg = "db_update_date_config() is deprecated; use db_wn_upsert_date_config() instead."
  )
  db_wn_upsert_date_config(
    record_id = date_config_id,
    name = update_data$twn_date_name,
    desc = update_data$twn_date_desc,
    is_active = update_data$is_active %||% TRUE,
    user_id = update_data$updated_by
  )
}

#' Legacy Warning Notice Generic Config Upsert (Deprecated)
#' @description Deprecated wrapper dispatching to [db_wn_upsert_status_config()],
#'   [db_wn_upsert_type_config()], or [db_wn_upsert_date_config()].
#' @param table_type Character scalar (`"status"`, `"type"`, or `"date"`).
#' @param record_id Optional integer scalar. Existing config ID to update.
#' @param name Character scalar. Config name.
#' @param desc Character scalar. Config description.
#' @param web_header Optional character scalar (for `"type"` only).
#' @param is_active Logical scalar. Active flag.
#' @param user_id Integer scalar. Acting user ID.
#' @export
db_wn_upsert_config_row <- function(
  table_type,
  record_id = NULL,
  name,
  desc,
  web_header = NULL,
  is_active = TRUE,
  user_id
) {
  .Deprecated(
    new = "db_wn_upsert_status_config",
    package = "dauPortalTools",
    msg = "db_wn_upsert_config_row() is deprecated; use db_wn_upsert_status_config(), db_wn_upsert_type_config(), or db_wn_upsert_date_config() instead."
  )
  switch(
    as.character(table_type),
    "status" = db_wn_upsert_status_config(
      record_id = record_id,
      name = name,
      desc = desc,
      is_active = is_active,
      user_id = user_id
    ),
    "type" = db_wn_upsert_type_config(
      record_id = record_id,
      name = name,
      desc = desc,
      web_header = web_header,
      is_active = is_active,
      user_id = user_id
    ),
    "date" = db_wn_upsert_date_config(
      record_id = record_id,
      name = name,
      desc = desc,
      is_active = is_active,
      user_id = user_id
    ),
    list(ok = FALSE, error = paste("Invalid table_type:", table_type))
  )
}

#' Legacy Warning Notice Actions Query (Deprecated)
#' @description Deprecated wrapper for [db_wn_get_record_dates()].
#' @param twn_id Integer scalar. Warning notice ID.
#' @export
db_get_notice_actions <- function(twn_id) {
  .Deprecated(
    new = "db_wn_get_record_dates",
    package = "dauPortalTools",
    msg = "db_get_notice_actions() is deprecated; use db_wn_get_record_dates() instead."
  )
  db_wn_get_record_dates(wn_id = twn_id)
}

#' Legacy User Watched Warning Notices Query (Deprecated)
#' @description Deprecated wrapper for [db_wn_get_user_watched_notices()].
#' @param user_id Integer scalar. Canonical user ID.
#' @export
db_get_user_watched_notices <- function(user_id) {
  .Deprecated(
    new = "db_wn_get_user_watched_notices",
    package = "dauPortalTools",
    msg = "db_get_user_watched_notices() is deprecated; use db_wn_get_user_watched_notices() instead."
  )
  db_wn_get_user_watched_notices(user_id = user_id)
}

# ------------------------------------------------------------------------------
# Legacy Timeline Functions (Migrated to R/db-timeline.R)
# ------------------------------------------------------------------------------

#' Legacy School Timeline Query (Deprecated)
#' @description Deprecated wrapper for [db_timeline_get_school()].
#' @param urn Numeric or character scalar. School URN.
#' @param conn Deprecated. Ignored.
#' @export
db_get_school_timeline <- function(urn, conn = NULL) {
  .Deprecated(
    new = "db_timeline_get_school",
    package = "dauPortalTools",
    msg = "db_get_school_timeline() is deprecated; use db_timeline_get_school() instead."
  )
  db_timeline_get_school(urn = urn, include_ofsted = TRUE) %||% data.frame()
}

#' Legacy Trust Timeline Query (Deprecated)
#' @description Deprecated wrapper for [db_timeline_get_trust()].
#' @param trust_ref Character scalar. Trust reference code.
#' @export
db_get_trust_timeline <- function(trust_ref) {
  .Deprecated(
    new = "db_timeline_get_trust",
    package = "dauPortalTools",
    msg = "db_get_trust_timeline() is deprecated; use db_timeline_get_trust() instead."
  )
  db_timeline_get_trust(trust_ref = trust_ref) %||% data.frame()
}

#' Legacy Diocese Timeline Query (Deprecated)
#' @description Deprecated wrapper for [db_timeline_get_diocese()].
#' @param diocese Character scalar. Diocese name.
#' @export
db_get_diocese_timeline <- function(diocese) {
  .Deprecated(
    new = "db_timeline_get_diocese",
    package = "dauPortalTools",
    msg = "db_get_diocese_timeline() is deprecated; use db_timeline_get_diocese() instead."
  )
  db_timeline_get_diocese(diocese = diocese) %||% data.frame()
}

#' Legacy Local Authority Timeline Query (Deprecated)
#' @description Deprecated wrapper for [db_timeline_get_la()].
#' @param la Character scalar. Local authority name or code.
#' @export
db_get_la_timeline <- function(la) {
  .Deprecated(
    new = "db_timeline_get_la",
    package = "dauPortalTools",
    msg = "db_get_la_timeline() is deprecated; use db_timeline_get_la() instead."
  )
  db_timeline_get_la(la = la) %||% data.frame()
}

# ------------------------------------------------------------------------------
# Legacy Audit Log Functions (Migrated to R/db-audit.R)
# ------------------------------------------------------------------------------

#' Legacy System Audit Log Writer (Deprecated)
#' @description Deprecated wrapper for [db_audit_insert()].
#' @param user_id Integer scalar. Canonical user ID executing the action.
#' @param action_type Character scalar. Action classification.
#' @param target_table Character scalar. Physical database table altered.
#' @param record_id Optional character or integer scalar. Primary key identifier.
#' @param action_summary Character scalar. Narrative summary of the change.
#' @return Integer scalar rows affected (`0L` on error).
#' @export
db_write_audit_log <- function(
  user_id,
  action_type,
  target_table,
  record_id = NULL,
  action_summary
) {
  .Deprecated(
    new = "db_audit_insert",
    package = "dauPortalTools",
    msg = "db_write_audit_log() is deprecated; use db_audit_insert() instead."
  )
  db_audit_insert(
    user_id = user_id,
    action_type = action_type,
    target_table = target_table,
    action_summary = action_summary,
    record_id = record_id
  )
}

#' Legacy Platform System Audit Log Insert Bridge (Deprecated)
#' @description Deprecated wrapper for [db_audit_insert()].
#' @param conn Optional `DBIConnection` object.
#' @param app_id Integer scalar. Application ID.
#' @param user_id Integer scalar. Canonical user ID.
#' @param env_id Integer scalar. Environment ID.
#' @param action_type Character scalar. Database mutation operation.
#' @param target_table Character scalar. Physical table modified.
#' @param record_id Optional character or integer scalar. Altered row primary key.
#' @param action_summary Character scalar. Narrative summary.
#' @return Integer scalar rows affected (`0L` on error).
#' @export
db_insert_audit_log <- function(
  conn = NULL,
  app_id,
  user_id,
  env_id,
  action_type,
  target_table,
  record_id = NULL,
  action_summary
) {
  .Deprecated(
    new = "db_audit_insert",
    package = "dauPortalTools",
    msg = "db_insert_audit_log() is deprecated; use db_audit_insert() instead."
  )
  db_audit_insert(
    user_id = user_id,
    action_type = action_type,
    target_table = target_table,
    action_summary = action_summary,
    record_id = record_id,
    app_id = app_id,
    env_id = env_id,
    conn = conn
  )
}

#' Legacy Analytics Audit Log Insert Bridge (Deprecated)
#' @description Deprecated wrapper for [db_audit_insert()].
#' @param user_id Integer scalar. Canonical user ID executing the action.
#' @param action_type Character scalar. Action classification.
#' @param target_table Character scalar. Physical database table altered.
#' @param action_summary Character scalar. Narrative summary of the change.
#' @param record_id Optional character or integer scalar. Primary key identifier.
#' @param app_id Integer scalar. Application ID scope. Defaults to [utils_get_app_id()].
#' @param env_id Integer scalar. Hosting environment ID. Defaults to [utils_resolve_env_id()].
#' @param conn Optional `DBIConnection` object.
#' @param conn_name Character scalar. Connection alias. Defaults to `"dit"`.
#' @return Integer scalar rows affected (`0L` on error).
#' @export
db_analytics_insert_audit_log <- function(
  user_id,
  action_type,
  target_table,
  action_summary,
  record_id = NULL,
  app_id = utils_get_app_id(),
  env_id = utils_resolve_env_id(),
  conn = NULL,
  conn_name = "dit"
) {
  .Deprecated(
    new = "db_audit_insert",
    package = "dauPortalTools",
    msg = "db_analytics_insert_audit_log() is deprecated; use db_audit_insert() instead."
  )
  db_audit_insert(
    user_id = user_id,
    action_type = action_type,
    target_table = target_table,
    action_summary = action_summary,
    record_id = record_id,
    app_id = app_id,
    env_id = env_id,
    conn = conn,
    conn_name = conn_name
  )
}
