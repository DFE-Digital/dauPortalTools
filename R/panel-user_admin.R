# ==============================================================================
# File: R/panel-user_admin.R
# Purpose: Reusable Shiny module panel for managing application user roles
#
# Functions:
#   - panel_user_admin_ui()     : User access management panel UI
#   - panel_user_admin_server() : User access management panel server
#
# Dependencies: shiny, DT, stats, internal (db_roles_*, utils_*, log_event)
# ==============================================================================

#' Internal Helper: Build Role Edit Modal Dialog
#' @noRd
.panel_user_admin_role_modal <- function(ns, selected) {
  shiny::req(is.data.frame(selected), nrow(selected) == 1L)

  roles <- db_roles_get_all()
  choices <- if (!is.null(roles) && nrow(roles) > 0L) {
    stats::setNames(roles$role_id, roles$role_name)
  } else {
    character(0)
  }

  shiny::modalDialog(
    title = paste0("Change Role for ", selected$username),
    easyClose = TRUE,
    footer = NULL,
    shiny::tagList(
      shiny::selectInput(
        ns("selected_role_id"),
        "Role:",
        choices = choices,
        selected = selected$role_id
      ),
      shiny::actionButton(
        ns("apply_role_change"),
        "Apply",
        class = "btn-primary"
      )
    )
  )
}

#' User Administration Panel UI
#'
#' Defines the user interface for the user and role administration panel,
#' displaying a selectable `DT` table of application users and a modal slot
#' for role edits. Intended to sit inside an existing admin page or tabset.
#'
#' @param id Character scalar. Shiny module namespace identifier.
#'
#' @return A `shiny::tagList` containing UI elements for the panel.
#' @seealso [panel_user_admin_server()], [DT::DTOutput()]
#' @export
#' @examples
#' \dontrun{
#' dauPortalTools::panel_user_admin_ui(id = "user_admin")
#' }
panel_user_admin_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::h3("User Access Management"),
    DT::DTOutput(ns("user_table")),
    shiny::uiOutput(ns("role_modal_ui"))
  )
}

#' User Administration Panel Server
#'
#' Server logic for [panel_user_admin_ui()]. Loads users for the active
#' application via [db_roles_get_app_users()], opens a role-edit modal on row
#' click, and persists updates via [db_roles_update_user_role()].
#'
#' @param id Character scalar. Shiny module namespace identifier matching
#'   [panel_user_admin_ui()].
#'
#' @return A `shiny::moduleServer` instance.
#' @seealso [panel_user_admin_ui()], [db_roles_get_app_users()],
#'   [db_roles_update_user_role()]
#' @export
#' @examples
#' \dontrun{
#' dauPortalTools::panel_user_admin_server(id = "user_admin")
#' }
panel_user_admin_server <- function(id) {
  log_event(
    sprintf("Initializing panel_user_admin_server module with id '%s'", id),
    debug = TRUE
  )

  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    app_id <- utils_get_app_id()
    admin_token <- utils_get_user(session = session, fallback = "Guest")
    admin_user_id <- utils_resolve_user(admin_token)

    log_event(
      sprintf(
        "User Admin panel active. Admin UID: %s for App ID: %s",
        admin_user_id,
        app_id
      ),
      debug = TRUE
    )

    users_data <- shiny::reactiveVal(
      db_roles_get_app_users(app_id = app_id) %||% data.frame()
    )

    active_selected_user <- shiny::reactiveVal(NULL)

    output$user_table <- DT::renderDT({
      df <- users_data()
      shiny::req(df)

      DT::datatable(
        df,
        selection = "single",
        rownames = FALSE,
        options = list(
          pageLength = 20,
          dom = "frtip",
          autoWidth = TRUE
        )
      )
    })

    shiny::observeEvent(input$user_table_cell_clicked, {
      click <- input$user_table_cell_clicked
      shiny::req(click$row)

      df <- users_data()
      shiny::req(nrow(df) >= click$row)
      selected <- df[click$row, , drop = FALSE]

      active_selected_user(selected)
      shiny::showModal(.panel_user_admin_role_modal(ns, selected))
    })

    shiny::observeEvent(input$apply_role_change, {
      shiny::req(active_selected_user(), input$selected_role_id)

      user_info <- active_selected_user()
      target_uid <- as.integer(user_info$user_id[1])
      new_role_id <- as.integer(input$selected_role_id)

      log_event(sprintf(
        "Admin UID %s updating role for target UID %s to role_id %s (app_id: %s)",
        admin_user_id,
        target_uid,
        new_role_id,
        app_id
      ))

      db_roles_update_user_role(
        user_id = target_uid,
        role_id = new_role_id,
        app_id = app_id,
        assigned_by = admin_user_id
      )

      shiny::removeModal()
      active_selected_user(NULL)

      users_data(db_roles_get_app_users(app_id = app_id) %||% data.frame())
    })
  })
}
