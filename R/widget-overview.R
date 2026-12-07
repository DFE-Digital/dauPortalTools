# ==============================================================================
# File: R/widget-overview.R
# Purpose: Entity overview widgets for Schools, Trusts, LAs, and Dioceses
#
# Functions:
#   - widget_overview_school() : Tabbed GOV.UK school profile & links widget
#   - widget_overview_trust()  : Tabbed GOV.UK trust details & academy list widget
#   - widget_overview_entity() : Summary overview widget for Trust, LA, or Diocese
#
# Dependencies: DBI, glue, htmltools, shiny, shinyGovstyle, tools,
#               internal (sql_manager, utils_*, ui_chrome_link, *_url, log_event)
# ==============================================================================

#' Render School Overview Widget
#'
#' Queries the latest `[Edubase]` snapshot for `urn` and renders a tabbed
#' GOV.UK-styled school profile (School Details, Trust Details, More Details,
#' and Important Links).
#'
#' @param urn Numeric or character scalar. School URN.
#' @param id Character scalar. HTML container ID. Defaults to
#'   `paste0("school_overview_", urn)`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `shiny::div` UI element.
#' @seealso [widget_overview_trust()], [widget_overview_entity()]
#' @export
widget_overview_school <- function(
  urn,
  id = paste0("school_overview_", urn),
  conn_name = "dit"
) {
  start_time <- Sys.time()
  log_event(
    glue::glue("Starting widget_overview_school with urn: {urn}"),
    debug = TRUE
  )
  on.exit(
    log_event(glue::glue(
      "Finished widget_overview_school in {round(difftime(Sys.time(), start_time, units = 'secs'), 2)} seconds"
    )),
    add = TRUE
  )

  schema <- utils_resolve_schema("db_schema_00c")

  summary_data <- tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      sql_command <- glue::glue_sql(
        "
        SELECT
          [URN]                            AS [urn],
          [EstablishmentName]              AS [school_name],
          [LA (name)]                      AS [la],
          [GOR (name)]                     AS [region],
          [TypeOfEstablishment (name)]     AS [school_type],
          [EstablishmentTypeGroup (name)]  AS [school_type_group],
          [OpenDate]                       AS [open_date],
          [CloseDate]                      AS [close_date],
          [ReasonEstablishmentClosed (name)] AS [reason_closed],
          [PhaseOfEducation (name)]        AS [phase],
          [ReligiousCharacter (name)]      AS [religious_character],
          [Diocese (name)]                 AS [diocese_name],
          [Gender (name)]                  AS [gender],
          [NumberOfPupils]                 AS [pupil_number],
          [PercentageFSM]                  AS [perc_fsm],
          [Trusts (code)]                  AS [trust_ref],
          [Trusts (name)]                  AS [trust_name],
          [SchoolWebsite]                  AS [school_website]
        FROM {`schema`}.[Edubase]
        WHERE [URN] = {urn}
          AND [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema`}.[Edubase]);
        ",
        .con = conn
      )

      utils_db_get_query(conn, sql_command)
    },
    error = function(e) {
      log_event(paste0("widget_overview_school failed: ", e$message), type = 2)
      NULL
    }
  )

  if (is.null(summary_data) || nrow(summary_data) == 0L) {
    return(
      shiny::div(
        id = id,
        shinyGovstyle::heading_text("School Overview", size = "l"),
        shiny::tags$p(
          class = "govuk-body",
          "No data available for this school."
        )
      )
    )
  }

  row <- summary_data[1, , drop = FALSE]
  is_closed <- !is.na(row$close_date)
  status_tag <- if (is_closed) {
    shiny::tags$strong(
      class = "govuk-tag govuk-tag--red",
      style = "margin-left: 15px; vertical-align: middle;",
      "Closed"
    )
  } else {
    shiny::tags$strong(
      class = "govuk-tag govuk-tag--green",
      style = "margin-left: 15px; vertical-align: middle;",
      "Open"
    )
  }

  tabs <- list()

  tabs[["School Details"]] <- list(
    "LA" = row$la,
    "Region" = row$region,
    "Type" = row$school_type,
    "Group" = row$school_type_group,
    "Opened" = if (!is.na(row$open_date)) {
      format(as.Date(row$open_date), "%d-%m-%Y")
    } else {
      "Unknown"
    }
  )

  if (is_closed) {
    tabs[["School Details"]] <- c(
      tabs[["School Details"]],
      list(
        "Closed" = format(as.Date(row$close_date), "%d-%m-%Y"),
        "Reason" = row$reason_closed
      )
    )
  }

  has_trust <- !is.na(row$trust_ref) &&
    nzchar(trimws(as.character(row$trust_ref)))
  if (has_trust) {
    tabs[["Trust Details"]] <- list(
      "Trust Ref" = row$trust_ref,
      "Trust Name" = row$trust_name
    )
  }

  fsm_formatted <- if (!is.na(row$perc_fsm)) {
    paste0(row$perc_fsm, "%")
  } else {
    "Data Not Available"
  }
  tabs[["More Details"]] <- list(
    "Phase" = row$phase,
    "Religious character" = row$religious_character,
    "Diocese" = row$diocese_name,
    "Gender" = row$gender,
    "Pupils" = if (!is.na(row$pupil_number)) {
      prettyNum(row$pupil_number, big.mark = ",")
    } else {
      "0"
    },
    "% FSM" = fsm_formatted
  )

  links <- c(
    slic_urn_url(row$urn),
    row$school_website,
    ofsted_url(row$urn),
    gias_school_url(row$urn)
  )
  link_names <- c("SLIC", "Website", "Ofsted Reports", "GIAS")

  if (
    has_trust &&
      !is.na(row$trust_name) &&
      nzchar(trimws(as.character(row$trust_name)))
  ) {
    links <- c(links, gias_trust_url(row$trust_ref))
    link_names <- c(link_names, paste(row$trust_name, "GIAS Trust"))
  }
  names(links) <- link_names

  tabs[["Important Links"]] <- htmltools::tags$ul(
    class = "govuk-list govuk-list--spaced",
    lapply(seq_along(links), function(i) {
      link_el <- ui_chrome_link(links[[i]], names(links)[i])
      if (!is.null(link_el)) htmltools::tags$li(link_el) else NULL
    })
  )

  tab_buttons <- shiny::tags$div(
    class = "govuk-tabs-nav-wrapper",
    shiny::tags$ul(
      class = "govuk-tabs__list",
      lapply(names(tabs), function(tab) {
        is_first <- identical(tab, names(tabs)[1])
        shiny::tags$li(
          class = if (is_first) {
            "govuk-tabs__list-item govuk-tabs__list-item--selected"
          } else {
            "govuk-tabs__list-item"
          },
          shiny::tags$a(
            class = "govuk-tabs__tab custom-tab-trigger",
            `data-tab` = tab,
            href = "javascript:void(0);",
            tab
          )
        )
      })
    )
  )

  tab_contents <- shiny::tags$div(
    class = "govuk-tabs__panels-container",
    lapply(names(tabs), function(tab) {
      content <- tabs[[tab]]
      is_first <- identical(tab, names(tabs)[1])

      body <- if (identical(tab, "Important Links")) {
        content
      } else {
        shinyGovstyle::gov_summary(
          inputId = paste0(id, "_", gsub(" ", "_", tolower(tab))),
          headers = names(content),
          info = unname(content),
          border = TRUE
        )
      }

      shiny::tags$div(
        class = if (is_first) {
          "govuk-tabs__panel custom-tab-panel active"
        } else {
          "govuk-tabs__panel custom-tab-panel"
        },
        style = if (is_first) "display: block;" else "display: none;",
        `data-tab` = tab,
        body
      )
    })
  )

  tab_js <- shiny::tags$script(shiny::HTML(
    glue::glue(
      "
      (function() {{
        const root = document.getElementById('{id}');
        if (!root) return;

        root.querySelectorAll('.custom-tab-trigger').forEach(trigger => {{
          trigger.addEventListener('click', function(e) {{
            e.preventDefault();
            const targetTab = this.dataset.tab;
            const listItem = this.parentElement;

            root.querySelectorAll('.govuk-tabs__list-item').forEach(li => {{
              li.classList.remove('govuk-tabs__list-item--selected');
            }});
            root.querySelectorAll('.custom-tab-panel').forEach(panel => {{
              panel.style.display = 'none';
            }});

            listItem.classList.add('govuk-tabs__list-item--selected');
            const targetPanel = root.querySelector('.custom-tab-panel[data-tab=\"' + targetTab + '\"]');
            if (targetPanel) {{
              targetPanel.style.display = 'block';
            }}
          }});
        }});
      }})();
      "
    )
  ))

  tab_css <- shiny::tags$style(shiny::HTML(
    glue::glue(
      "
      #{id} .govuk-tabs-nav-wrapper {{ display: block !important; margin: 0 !important; padding: 0 !important; }}
      #{id} .govuk-tabs__list {{ list-style: none !important; padding: 0 !important; margin: 0 !important; border-bottom: 2px solid #b1b4b6 !important; display: flex !important; }}
      #{id} .govuk-tabs__list-item {{ margin-right: 5px !important; margin-bottom: -2px !important; list-style-type: none !important; }}
      #{id} .govuk-tabs__list-item::before {{ content: none !important; }}
      #{id} .govuk-tabs__tab {{ display: block !important; padding: 10px 20px !important; color: #1d70b8 !important; text-decoration: none !important; font-weight: bold !important; background: #f3f2f1 !important; border: 2px solid transparent !important; border-bottom: none !important; }}
      #{id} .govuk-tabs__list-item--selected .govuk-tabs__tab {{ background: #ffffff !important; color: #0b0c0c !important; border-color: #b1b4b6 !important; border-bottom: 2px solid #ffffff !important; }}
      #{id} .govuk-tabs__panel {{ border: 2px solid #b1b4b6 !important; border-top: none !important; padding: 20px !important; background: #ffffff !important; }}
      "
    )
  ))

  header_title_block <- shiny::tags$div(
    style = "display: flex; align-items: center; margin-bottom: 15px;",
    shinyGovstyle::heading_text(
      glue::glue("{row$school_name} ({row$urn})"),
      size = "l"
    ),
    status_tag
  )

  ui <- shinyGovstyle::gov_main_layout(
    header_title_block,
    tab_css,
    shiny::div(class = "govuk-tabs", tab_buttons, tab_contents),
    tab_js
  )

  shiny::div(
    id = id,
    class = "school-overview-wrapper govuk-!-margin-top-4",
    ui
  )
}

#' Render Trust Overview Widget
#'
#' Generates a tabbed GOV.UK-styled widget summarising trust details and
#' member academies from the latest `[Chains]` snapshot. Accepts either a
#' `trust_id` directly or a school `urn` to resolve the trust automatically.
#'
#' @param urn Optional numeric or character scalar. School URN used to look up
#'   `Trust_ID` when `trust_id` is `NULL`.
#' @param trust_id Optional character or numeric scalar. Trust identifier.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A Shiny UI object.
#' @seealso [widget_overview_school()], [widget_overview_entity()]
#' @export
widget_overview_trust <- function(
  urn = NULL,
  trust_id = NULL,
  conn_name = "dit"
) {
  start_time <- Sys.time()
  log_event(
    glue::glue(
      "Starting widget_overview_trust urn={urn %||% 'NULL'}, trust_id={trust_id %||% 'NULL'}"
    ),
    debug = TRUE
  )
  on.exit(
    log_event(glue::glue(
      "Finished widget_overview_trust in {round(difftime(Sys.time(), start_time, units = 'secs'), 2)} seconds"
    )),
    add = TRUE
  )

  if (is.null(trust_id) && is.null(urn)) {
    return(shinyGovstyle::gov_main_layout(
      size = "two-thirds",
      shinyGovstyle::heading_text("Trust Overview", size = "l"),
      shinyGovstyle::label_hint(
        "trust_overview_label",
        "Missing URN / Trust ID"
      ),
      shiny::p("Please supply a URN or a Trust_ID.")
    ))
  }

  schema_00c <- utils_resolve_schema("db_schema_00c")

  data_bundle <- tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      resolved_tid <- trust_id
      if (is.null(resolved_tid)) {
        tid_q <- glue::glue_sql(
          "
          SELECT TOP 1 [Trust_ID]
          FROM {`schema_00c`}.[Chains]
          WHERE [URN] = {urn}
            AND [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema_00c`}.[Chains]);
          ",
          .con = conn
        )
        tid_row <- utils_db_get_query(conn, tid_q)
        if (
          is.null(tid_row) || nrow(tid_row) == 0L || is.na(tid_row$Trust_ID[1])
        ) {
          return(list(status = "no_trust_for_urn"))
        }
        resolved_tid <- tid_row$Trust_ID[1]
      }

      details_q <- glue::glue_sql(
        "
        SELECT TOP 1
          [Trust_ID],
          [Trust_Name],
          [Trust_Type],
          [Trust_Region],
          [Number_In_Trust],
          [DateStamp]
        FROM {`schema_00c`}.[Chains]
        WHERE [Trust_ID] = {resolved_tid}
          AND [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema_00c`}.[Chains]);
        ",
        .con = conn
      )
      trust_details <- utils_db_get_query(conn, details_q)

      if (is.null(trust_details) || nrow(trust_details) == 0L) {
        return(list(status = "not_found", trust_id = resolved_tid))
      }

      schools_q <- glue::glue_sql(
        "
        SELECT
          [URN],
          [Academy_Name],
          [Local_Authority],
          [Region],
          [Date_Joined_Trust]
        FROM {`schema_00c`}.[Chains]
        WHERE [Trust_ID] = {resolved_tid}
          AND [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema_00c`}.[Chains])
        ORDER BY [Academy_Name];
        ",
        .con = conn
      )
      schools_df <- utils_db_get_query(conn, schools_q) %||% data.frame()

      list(
        status = "ok",
        trust_id = resolved_tid,
        details = trust_details[1, , drop = FALSE],
        schools = schools_df
      )
    },
    error = function(e) {
      log_event(paste0("widget_overview_trust failed: ", e$message), type = 2)
      list(status = "error", trust_id = trust_id)
    }
  )

  if (identical(data_bundle$status, "no_trust_for_urn")) {
    return(shinyGovstyle::gov_main_layout(
      size = "two-thirds",
      shinyGovstyle::heading_text(
        glue::glue("Trust Overview for URN {urn}"),
        size = "l"
      ),
      shinyGovstyle::label_hint("trust_overview_label", "Latest snapshot"),
      shiny::p("No trust found for this school in the latest snapshot.")
    ))
  }

  if (!identical(data_bundle$status, "ok")) {
    return(shinyGovstyle::gov_main_layout(
      size = "two-thirds",
      shinyGovstyle::heading_text(
        glue::glue("Trust Overview ({data_bundle$trust_id %||% urn})"),
        size = "l"
      ),
      shinyGovstyle::label_hint("trust_overview_label", "Latest snapshot"),
      shiny::p("Trust not found in the latest snapshot.")
    ))
  }

  td <- data_bundle$details
  schools_df <- data_bundle$schools

  safe_scalar <- function(x) {
    if (is.null(x) || length(x) == 0L || is.na(x[1])) "" else as.character(x[1])
  }

  trust_rows <- c(
    Trust_ID = safe_scalar(td$Trust_ID),
    Trust_Name = safe_scalar(td$Trust_Name),
    Trust_Type = safe_scalar(td$Trust_Type),
    Trust_Region = safe_scalar(td$Trust_Region),
    Number_In_Trust = safe_scalar(td$Number_In_Trust)
  )

  trust_details_html <- shiny::HTML(paste0(
    "<ul>",
    paste0(
      "<li><strong>",
      htmltools::htmlEscape(names(trust_rows)),
      ":</strong> ",
      htmltools::htmlEscape(unname(trust_rows)),
      "</li>",
      collapse = ""
    ),
    "</ul>"
  ))

  schools_table_html <- if (nrow(schools_df) == 0L) {
    shiny::HTML(
      "<p>No schools found for this trust in the latest snapshot.</p>"
    )
  } else {
    col_map <- c(
      URN = "URN",
      Academy_Name = "Academy name",
      Local_Authority = "LA",
      Region = "Region",
      Date_Joined_Trust = "Date joined trust"
    )
    render_df <- schools_df[, names(col_map), drop = FALSE]
    render_df[] <- lapply(render_df, function(x) {
      if (inherits(x, "Date")) format(x, "%Y-%m-%d") else as.character(x)
    })

    rows_html <- paste0(
      apply(render_df, 1, function(r) {
        paste0(
          "<tr class='govuk-table__row'>",
          paste0(
            "<td class='govuk-table__cell'>",
            htmltools::htmlEscape(ifelse(is.na(r), "", r)),
            "</td>",
            collapse = ""
          ),
          "</tr>"
        )
      }),
      collapse = ""
    )

    shiny::HTML(paste0(
      "<table class='govuk-table'>",
      "<thead class='govuk-table__head'><tr class='govuk-table__row'>",
      paste0(
        "<th scope='col' class='govuk-table__header'>",
        htmltools::htmlEscape(unname(col_map)),
        "</th>",
        collapse = ""
      ),
      "</tr></thead>",
      "<tbody class='govuk-table__body'>",
      rows_html,
      "</tbody></table>"
    ))
  }

  snapshot_txt <- safe_scalar(td$DateStamp)
  if (!nzchar(snapshot_txt)) {
    snapshot_txt <- "Latest snapshot"
  }

  shinyGovstyle::gov_main_layout(
    size = "two-thirds",
    shinyGovstyle::heading_text(
      glue::glue("{td$Trust_Name} ({td$Trust_ID})"),
      size = "l"
    ),
    shinyGovstyle::label_hint(
      "trust_summary_label",
      glue::glue("Snapshot: {snapshot_txt}")
    ),
    shinyGovstyle::govTabs(
      inputId = "trust_summary_tabs",
      tabs = list(
        shiny::tabPanel(title = "Trust Details", trust_details_html),
        shiny::tabPanel(title = "Schools in Trust", schools_table_html)
      )
    )
  )
}

#' Render Parent Entity Overview Widget (Trust, LA, or Diocese)
#'
#' Queries the latest `[Chains]` or `[Edubase]` snapshot for a Trust, Local
#' Authority, or Diocese code and renders a GOV.UK-styled summary card.
#'
#' @param entity_type Character scalar. One of `"trust"`, `"la"`, or `"diocese"`.
#' @param entity_id Character or numeric scalar. Trust ID, LA code, or Diocese code.
#' @param id Character scalar. HTML container ID.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `shiny::div` UI element.
#' @seealso [widget_overview_school()], [widget_overview_trust()]
#' @export
widget_overview_entity <- function(
  entity_type = c("trust", "la", "diocese"),
  entity_id,
  id = paste0("entity_overview_", entity_type[1], "_", entity_id),
  conn_name = "dit"
) {
  start_time <- Sys.time()
  entity_type <- match.arg(entity_type)

  log_event(
    glue::glue("Starting widget_overview_entity ({entity_type}: {entity_id})"),
    debug = TRUE
  )
  on.exit(
    log_event(glue::glue(
      "Finished widget_overview_entity for {entity_type} in {round(difftime(Sys.time(), start_time, units = 'secs'), 2)} seconds"
    )),
    add = TRUE
  )

  clean_id_str <- if (!missing(entity_id) && !is.null(entity_id)) {
    trimws(as.character(entity_id[1]))
  } else {
    NA_character_
  }

  if (is.na(clean_id_str) || !nzchar(clean_id_str)) {
    return(shiny::tags$div(
      class = "govuk-error-summary",
      style = "border: 4px solid #d4351c; padding: 15px; margin-top: 10px;",
      shiny::tags$h2(
        class = "govuk-error-summary__title",
        "Invalid Entity Identifier"
      ),
      shiny::p(shiny::tags$strong("Entity Context: "), entity_type)
    ))
  }

  schema <- utils_resolve_schema("db_schema_00c")

  entity_data <- tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      sql_command <- if (identical(entity_type, "trust")) {
        glue::glue_sql(
          "
          SELECT
            MAX([Trust_Name])     AS [entity_name],
            COUNT(DISTINCT [URN]) AS [open_schools_count]
          FROM {`schema`}.[Chains]
          WHERE [Trust_ID] = {clean_id_str}
            AND [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema`}.[Chains]);
          ",
          .con = conn
        )
      } else if (identical(entity_type, "la")) {
        glue::glue_sql(
          "
          SELECT
            MAX([LA (name)])                                 AS [entity_name],
            COUNT(CASE WHEN [CloseDate] IS NULL THEN 1 END)  AS [open_schools_count],
            COUNT(DISTINCT NULLIF([Trusts (code)], '0'))     AS [associated_trusts_count]
          FROM {`schema`}.[Edubase]
          WHERE [LA (code)] = {clean_id_str}
            AND [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema`}.[Edubase]);
          ",
          .con = conn
        )
      } else {
        glue::glue_sql(
          "
          SELECT
            MAX([Diocese (name)])                           AS [entity_name],
            COUNT(CASE WHEN [CloseDate] IS NULL THEN 1 END) AS [open_schools_count],
            (
              SELECT STRING_AGG(CAST(t.[t_name] AS VARCHAR(MAX)), ', ')
                WITHIN GROUP (ORDER BY t.[t_name])
              FROM (
                SELECT DISTINCT [Trusts (name)] AS [t_name]
                FROM {`schema`}.[Edubase]
                WHERE [Diocese (code)] = {clean_id_str}
                  AND NULLIF([Trusts (name)], '') IS NOT NULL
                  AND [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema`}.[Edubase])
              ) t
            ) AS [associated_trusts_list]
          FROM {`schema`}.[Edubase]
          WHERE [Diocese (code)] = {clean_id_str}
            AND [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema`}.[Edubase]);
          ",
          .con = conn
        )
      }

      utils_db_get_query(conn, sql_command)
    },
    error = function(e) {
      log_event(paste0("widget_overview_entity failed: ", e$message), type = 2)
      NULL
    }
  )

  if (
    is.null(entity_data) ||
      nrow(entity_data) == 0L ||
      is.na(entity_data$entity_name[1])
  ) {
    return(
      shiny::div(
        id = id,
        class = "govuk-error-summary",
        style = "background: #f3f2f1; padding: 20px; border-left: 10px solid #1d70b8;",
        shinyGovstyle::heading_text(
          paste(tools::toTitleCase(entity_type), "Record Missing"),
          size = "m"
        ),
        shiny::tags$p(
          class = "govuk-body",
          "The lookup executed successfully but returned zero rows from the database."
        ),
        shiny::tags$ul(
          class = "govuk-list",
          shiny::tags$li(
            shiny::tags$strong("Attempted Code Filter: "),
            clean_id_str
          )
        )
      )
    )
  }

  summary_headers <- c("Entity Code Identifier", "Total Active Open Schools")
  summary_info <- c(
    clean_id_str,
    prettyNum(entity_data$open_schools_count[1], big.mark = ",")
  )

  if (identical(entity_type, "la")) {
    summary_headers <- c(summary_headers, "Unique Operating MAT Trusts")
    summary_info <- c(
      summary_info,
      prettyNum(entity_data$associated_trusts_count[1], big.mark = ",")
    )
  }
  if (identical(entity_type, "trust")) {
    summary_headers[1] <- "Trust Group Code"
  }

  summary_list_ui <- shinyGovstyle::gov_summary(
    inputId = paste0(id, "_metrics_list"),
    headers = summary_headers,
    info = summary_info,
    border = TRUE
  )

  supplementary_ui <- NULL
  if (identical(entity_type, "diocese")) {
    trust_string <- entity_data$associated_trusts_list[1]
    supplementary_ui <- shiny::tags$div(
      class = "govuk-!-margin-top-6",
      style = "border-top: 2px solid #b1b4b6; padding-top: 20px;",
      shiny::tags$h3(
        class = "govuk-heading-m",
        "Associated MAT Trust Footprint Directory"
      ),
      if (!is.na(trust_string) && nzchar(trust_string)) {
        shiny::tags$ul(
          class = "govuk-list govuk-list--bullet govuk-list--spaced",
          style = "padding-left: 20px;",
          lapply(strsplit(trust_string, ", ")[[1]], function(trust) {
            shiny::tags$li(
              class = "govuk-body",
              style = "margin-bottom: 5px;",
              trust
            )
          })
        )
      } else {
        shiny::p(shiny::em(
          class = "text-muted",
          "No corporate trusts currently mapped under this diocese."
        ))
      }
    )
  }

  tag_class <- if (identical(entity_type, "trust")) {
    "govuk-tag--blue"
  } else if (identical(entity_type, "la")) {
    "govuk-tag--purple"
  } else {
    "govuk-tag--turquoise"
  }

  header_title_block <- shiny::tags$div(
    style = "display: flex; align-items: center; justify-content: flex-start; margin-bottom: 5px; flex-wrap: wrap; gap: 15px;",
    shinyGovstyle::heading_text(entity_data$entity_name[1], size = "l"),
    shiny::tags$strong(
      class = paste("govuk-tag", tag_class),
      style = "vertical-align: middle; font-size: 14px; padding: 4px 8px;",
      tools::toTitleCase(entity_type)
    )
  )

  wide_layout_css <- shiny::tags$style(shiny::HTML(paste0(
    "
    #",
    id,
    " .govuk-summary-list { width: 100% !important; max-width: 100% !important; display: table !important; margin-bottom: 25px !important; }
    #",
    id,
    " .govuk-summary-list__row { display: table-row !important; }
    #",
    id,
    " .govuk-summary-list__key, #",
    id,
    " .govuk-summary-list__value { display: table-cell !important; padding: 12px 15px !important; }
    "
  )))

  ui_layout <- shinyGovstyle::gov_main_layout(
    wide_layout_css,
    header_title_block,
    shiny::div(
      class = "govuk-!-margin-top-4",
      summary_list_ui,
      supplementary_ui
    )
  )

  shiny::div(
    id = id,
    class = "entity-overview-wrapper govuk-!-margin-top-2",
    style = "width: 100% !important; max-width: 100% !important;",
    ui_layout
  )
}
