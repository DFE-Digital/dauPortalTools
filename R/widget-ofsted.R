# ==============================================================================
# File: R/widget-ofsted.R
# Purpose: Reusable GOV.UK-styled Ofsted inspection widgets and scorecards
#
# Functions:
#   - widget_ofsted_history()   : Tabbed latest & historical Ofsted inspection widget
#   - widget_ofsted_slim_card() : Compact Ofsted outcome card from a row df
#   - widget_ofsted_card()      : Modern report-card scorecard by URN
#   - widget_ofsted_shj_card()  : Single Headline Judgement card by URN
#   - widget_ofsted_sj_card()   : Pre-09/25 4 Sub-Judgements card by URN
#
# Dependencies: DBI, glue, gt, htmltools, shiny, shinyGovstyle, tools,
#               internal (db_ofsted_weekly_*, sql_manager, utils_*, log_event)
# ==============================================================================

# --- Internal Style & Tile Helpers --------------------------------------------

#' Internal Helper: Style Judgment Badges (Modern Framework)
#' @noRd
.ofsted_badge <- function(val) {
  if (
    is.null(val) ||
      length(val) == 0L ||
      is.na(val[1]) ||
      !nzchar(trimws(as.character(val[1])))
  ) {
    return(NULL)
  }

  val_clean <- trimws(as.character(val[1]))
  val_lower <- tolower(val_clean)

  style <- if (grepl("exceptional", val_lower)) {
    "background-color: #4c2c92; color: #ffffff; font-weight: 700;"
  } else if (grepl("strong standard|exemplary", val_lower)) {
    "background-color: #003078; color: #ffffff; font-weight: 600;"
  } else if (grepl("expected standard|expected", val_lower)) {
    "background-color: #1d70b8; color: #ffffff; font-weight: 500;"
  } else if (grepl("needs attention", val_lower)) {
    "background-color: #ffdd00; color: #0b0c0c; font-weight: 700;"
  } else if (grepl("urgent improvement|urgent", val_lower)) {
    "background-color: #d4351c; color: #ffffff; font-weight: 700;"
  } else if (grepl("^not met$", val_lower)) {
    "background-color: #d4351c; color: #ffffff; font-weight: 700;"
  } else if (grepl("^met$", val_lower)) {
    "background-color: #00703c; color: #ffffff; font-weight: 700;"
  } else {
    "background-color: #f3f2f1; color: #0b0c0c; border: 1px solid #b1b4b6;"
  }

  shiny::tags$span(
    style = paste0(
      "display: inline-block; padding: 4px 14px; border-radius: 16px; ",
      "font-size: 13px; line-height: 1.2; letter-spacing: 0.2px; ",
      style
    ),
    val_clean
  )
}

#' Internal Helper: Style 4-Point Scale Pills (SHJ and SJ eras)
#' @noRd
.ofsted_4point_badge <- function(val) {
  if (
    is.null(val) ||
      length(val) == 0L ||
      is.na(val[1]) ||
      !nzchar(trimws(as.character(val[1])))
  ) {
    return(NULL)
  }

  val_clean <- trimws(as.character(val[1]))
  val_lower <- tolower(val_clean)

  style <- if (grepl("outstanding", val_lower)) {
    "background-color: #00703c; color: #ffffff; font-weight: bold;"
  } else if (grepl("good", val_lower)) {
    "background-color: #1d70b8; color: #ffffff; font-weight: bold;"
  } else if (grepl("requires improvement", val_lower)) {
    "background-color: #ffdd00; color: #0b0c0c; font-weight: bold;"
  } else if (grepl("inadequate", val_lower)) {
    "background-color: #d4351c; color: #ffffff; font-weight: bold;"
  } else {
    "background-color: #f3f2f1; color: #0b0c0c; border: 1px solid #b1b4b6;"
  }

  shiny::tags$span(
    style = paste0(
      "display: inline-block; padding: 4px 14px; border-radius: 16px; ",
      "font-size: 13px; line-height: 1.2; letter-spacing: 0.2px; ",
      style
    ),
    val_clean
  )
}

#' Internal Helper: Render Individual Scorecard Tile
#' @noRd
.ofsted_metric_tile <- function(label, value, is_four_point = FALSE) {
  if (
    is.null(value) ||
      length(value) == 0L ||
      is.na(value[1]) ||
      !nzchar(trimws(as.character(value[1])))
  ) {
    return(NULL)
  }

  badge_el <- if (is_four_point) {
    .ofsted_4point_badge(value[1])
  } else {
    .ofsted_badge(value[1])
  }

  shiny::tags$div(
    style = paste(
      "background-color: #f8f8f8;",
      "border: 1px solid #e2e2e2;",
      "border-radius: 4px;",
      "padding: 10px 14px;",
      "min-height: 68px;",
      "display: flex;",
      "flex-direction: column;",
      "justify-content: space-between;"
    ),
    shiny::tags$span(
      style = "font-size: 13px; color: #505a5f; margin-bottom: 6px;",
      label
    ),
    shiny::tags$div(badge_el)
  )
}

# --- Tabbed Ofsted History Widget ---------------------------------------------

#' Render Ofsted Inspection History Widget
#'
#' Generates a GOV.UK-styled tabbed Ofsted inspection widget (**Latest
#' Inspection** and **Inspection History**) for a school `urn` across both
#' `[ofsted_weekly_graded]` and `[ofsted_weekly_graded_pre0925]`.
#'
#' @param urn Character or numeric scalar. School URN.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A Shiny UI object.
#' @seealso [widget_overview_school()], [db_ofsted_weekly_get_record()]
#' @export
#' @examples
#' \dontrun{
#' widget_ofsted_history(urn = 123456)
#' }
widget_ofsted_history <- function(urn, conn_name = "dit") {
  start_time <- Sys.time()
  log_event(
    glue::glue("Starting widget_ofsted_history with urn: {urn}"),
    debug = TRUE
  )
  on.exit(
    log_event(glue::glue(
      "Finished widget_ofsted_history in {round(difftime(Sys.time(), start_time, units = 'secs'), 2)}s"
    )),
    add = TRUE
  )

  urn_val <- suppressWarnings(as.integer(as.character(urn)))
  if (length(urn_val) != 1L || is.na(urn_val)) {
    return(shinyGovstyle::gov_main_layout(
      htmltools::tags$p("Invalid URN provided.")
    ))
  }

  schema_01sr <- utils_resolve_schema("db_schema_01sr")
  schema_01a <- utils_resolve_schema("db_schema_01a")

  fetched <- tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      sql_new <- glue::glue_sql(
        "
        SELECT
          TRY_CAST([urn] AS INT) AS [urn],
          [school_name],
          [inspection_date],
          [inclusion],
          [curriculum_and_teaching],
          [achievement],
          [attendance_and_behaviour],
          [personal_development_and_wellbeing],
          [leadership_and_governance],
          [safeguarding_standards],
          [coc] AS [category_of_concern]
        FROM {`schema_01sr`}.[ofsted_weekly_graded]
        WHERE [urn] = {urn_val}
        ORDER BY [inspection_date] DESC;
        ",
        .con = conn
      )

      newfw <- tryCatch(
        utils_db_get_query(conn, sql_new),
        error = function(e) {
          log_event(
            glue::glue("New framework query error: {e$message}"),
            type = 2
          )
          data.frame()
        }
      )

      sql_old <- glue::glue_sql(
        "
        SELECT
          TRY_CAST([urn] AS INT) AS [urn],
          [inspection_date],
          [quality_of_education],
          [behaviour_and_attitudes],
          [personal_development],
          [effectiveness_of_leadership_and_management],
          [category_of_concern],
          [safeguarding_effective],
          [published_date]
        FROM {`schema_01a`}.[ofsted_weekly_graded_pre0925]
        WHERE [urn] = {urn_val}
        ORDER BY [inspection_date] DESC;
        ",
        .con = conn
      )

      oldfw <- tryCatch(
        utils_db_get_query(conn, sql_old),
        error = function(e) {
          log_event(
            glue::glue("Old framework query error: {e$message}"),
            type = 2
          )
          data.frame()
        }
      )

      list(
        newfw = if (is.null(newfw)) data.frame() else newfw,
        oldfw = if (is.null(oldfw)) data.frame() else oldfw
      )
    },
    error = function(e) {
      log_event(
        paste0("widget_ofsted_history connection failed: ", e$message),
        type = 2
      )
      list(newfw = data.frame(), oldfw = data.frame())
    }
  )

  newfw <- fetched$newfw
  oldfw <- fetched$oldfw

  to_date_safe <- function(x) {
    if (inherits(x, "Date")) {
      return(x)
    }
    suppressWarnings(as.Date(x))
  }
  or_default <- function(a, b) {
    if (is.null(a) || length(a) == 0L || is.na(a[1])) b else a[1]
  }

  grade_pill <- function(value) {
    val <- trimws(as.character(or_default(value, "Unknown")))
    cls <- switch(
      tolower(val),
      "exceptional" = "ofsted-exceptional",
      "strong standard" = "ofsted-strong",
      "expected standard" = "ofsted-expected",
      "needs attention" = "ofsted-needs-attention",
      "urgent improvement" = "ofsted-urgent",
      "ofsted-unknown"
    )
    htmltools::tags$span(
      class = paste("ofsted-pill", cls),
      role = "text",
      `aria-label` = paste0("Grade: ", val),
      val
    )
  }

  legacy_pill <- function(value) {
    val <- trimws(as.character(or_default(value, "Unknown")))
    cls <- switch(
      tolower(val),
      "outstanding" = "ofsted-legacy-outstanding",
      "good" = "ofsted-legacy-good",
      "requires improvement" = "ofsted-legacy-ri",
      "inadequate" = "ofsted-legacy-inadequate",
      "ofsted-unknown"
    )
    htmltools::tags$span(
      class = paste("ofsted-pill", cls),
      role = "text",
      `aria-label` = paste0("Legacy grade: ", val),
      val
    )
  }

  safeguarding_panel <- function(flag) {
    raw <- tolower(trimws(as.character(or_default(flag, "Not known"))))
    state <- if (raw %in% c("met", "yes", "effective", "true", "1")) {
      "met"
    } else if (raw %in% c("not met", "no", "not effective", "false", "0")) {
      "not met"
    } else {
      "unknown"
    }
    cls <- switch(state, "met" = "met", "not met" = "not-met", "unknown")
    txt <- if (state == "unknown") "Not known" else tools::toTitleCase(state)

    htmltools::tags$div(
      class = paste("ofsted-safeguarding-panel", cls),
      role = "group",
      `aria-label` = paste0("Safeguarding standards: ", txt),
      htmltools::tags$div(
        class = "ofsted-safeguarding-title",
        "Safeguarding standards"
      ),
      htmltools::tags$div(
        class = "ofsted-safeguarding-value",
        htmltools::tags$strong(txt)
      )
    )
  }

  grades_table_new <- function(row) {
    areas <- c(
      "Inclusion" = row$inclusion,
      "Curriculum & teaching" = row$curriculum_and_teaching,
      "Achievement" = row$achievement,
      "Attendance & behaviour" = row$attendance_and_behaviour,
      "Personal development & well-being" = row$personal_development_and_wellbeing,
      "Leadership & governance" = row$leadership_and_governance
    )
    rows <- Map(
      function(k, v) {
        htmltools::tags$tr(
          htmltools::tags$th(scope = "row", k),
          htmltools::tags$td(grade_pill(v))
        )
      },
      names(areas),
      unname(areas)
    )
    htmltools::tags$table(
      class = "ofsted-grades-table",
      htmltools::tags$thead(
        htmltools::tags$tr(
          htmltools::tags$th(scope = "col", "Area"),
          htmltools::tags$th(scope = "col", "Grade")
        )
      ),
      htmltools::tags$tbody(htmltools::tagList(rows))
    )
  }

  grades_table_old <- function(row) {
    areas <- c(
      "Quality of education" = row$quality_of_education,
      "Behaviour & attitudes" = row$behaviour_and_attitudes,
      "Personal development" = row$personal_development,
      "Leadership & management" = row$effectiveness_of_leadership_and_management
    )
    rows <- Map(
      function(k, v) {
        htmltools::tags$tr(
          htmltools::tags$th(scope = "row", k),
          htmltools::tags$td(legacy_pill(v))
        )
      },
      names(areas),
      unname(areas)
    )
    htmltools::tags$table(
      class = "ofsted-grades-table",
      htmltools::tags$thead(
        htmltools::tags$tr(
          htmltools::tags$th(scope = "col", "Area"),
          htmltools::tags$th(scope = "col", "Grade")
        )
      ),
      htmltools::tags$tbody(htmltools::tagList(rows))
    )
  }

  grades_explained_details <- htmltools::tags$details(
    class = "ofsted-details",
    open = NA,
    htmltools::tags$summary("Our grades explained"),
    htmltools::tags$div(
      class = "ofsted-details-body",
      htmltools::tags$ul(
        htmltools::tags$li(
          htmltools::tags$strong("Exceptional"),
          " \u2013 practice among the very best nationally, going beyond strong standards."
        ),
        htmltools::tags$li(
          htmltools::tags$strong("Strong standard"),
          " \u2013 all expected standards are securely and consistently met, plus additional strengths."
        ),
        htmltools::tags$li(
          htmltools::tags$strong("Expected standard"),
          " \u2013 all required standards are met (legal + professional expectations)."
        ),
        htmltools::tags$li(
          htmltools::tags$strong("Needs attention"),
          " \u2013 not yet at the expected standard; aspects are inconsistent or incomplete."
        ),
        htmltools::tags$li(
          htmltools::tags$strong("Urgent improvement"),
          " \u2013 urgent action required to provide a suitable standard of education and/or care."
        ),
        htmltools::tags$li(htmltools::tags$em(
          "Safeguarding is evaluated separately as ",
          htmltools::tags$strong("met / not met"),
          "."
        ))
      ),
      htmltools::tags$p(
        class = "ofsted-source-hint",
        "Aligned to Ofsted\u2019s report-card guidance (Dec 2025; updated Feb 2026)."
      )
    )
  )

  if (nrow(newfw) > 0L) {
    newfw$inspection_date <- to_date_safe(newfw$inspection_date)
    newfw <- newfw[
      order(newfw$inspection_date, decreasing = TRUE),
      ,
      drop = FALSE
    ]
  }
  if (nrow(oldfw) > 0L) {
    oldfw$inspection_date <- to_date_safe(oldfw$inspection_date)
    oldfw <- oldfw[
      order(oldfw$inspection_date, decreasing = TRUE),
      ,
      drop = FALSE
    ]
  }

  if (nrow(newfw) > 0L) {
    latest_new <- newfw[1, , drop = FALSE]
    latest_panel <- htmltools::tagList(
      htmltools::tags$div(
        class = "ofsted-top-row",
        htmltools::tags$div(
          class = "ofsted-inspection-date",
          htmltools::tags$div(class = "ofsted-label", "Inspection date"),
          htmltools::tags$div(
            class = "ofsted-date",
            format(latest_new$inspection_date, "%d %B %Y")
          )
        ),
        safeguarding_panel(latest_new$safeguarding_standards)
      ),
      htmltools::tags$div(
        class = "ofsted-section",
        htmltools::tags$h3(class = "ofsted-h3", "Inspection grades"),
        grades_table_new(latest_new)
      ),
      htmltools::tags$div(class = "ofsted-section", grades_explained_details)
    )
  } else if (nrow(oldfw) > 0L) {
    latest_old <- oldfw[1, , drop = FALSE]
    latest_panel <- htmltools::tagList(
      htmltools::tags$div(
        class = "ofsted-top-row",
        htmltools::tags$div(
          class = "ofsted-inspection-date",
          htmltools::tags$div(class = "ofsted-label", "Inspection date"),
          htmltools::tags$div(
            class = "ofsted-date",
            format(latest_old$inspection_date, "%d %B %Y")
          )
        ),
        safeguarding_panel(latest_old$safeguarding_effective)
      ),
      htmltools::tags$div(
        class = "ofsted-section",
        htmltools::tags$h3(
          class = "ofsted-h3",
          "Inspection judgements (legacy framework)"
        ),
        grades_table_old(latest_old)
      ),
      htmltools::tags$div(
        class = "ofsted-section",
        htmltools::tags$p(
          class = "ofsted-note",
          "This inspection used the previous framework (4 judgements)."
        )
      )
    )
  } else {
    latest_panel <- htmltools::tags$p("No Ofsted data found for this URN.")
  }

  new_hist_cols <- intersect(
    c(
      "inspection_date",
      "inclusion",
      "curriculum_and_teaching",
      "achievement",
      "attendance_and_behaviour",
      "personal_development_and_wellbeing",
      "leadership_and_governance",
      "safeguarding_standards",
      "category_of_concern"
    ),
    names(newfw)
  )
  new_hist <- if (nrow(newfw) > 0L) {
    newfw[, new_hist_cols, drop = FALSE]
  } else {
    data.frame()
  }

  old_hist_cols <- intersect(
    c(
      "inspection_date",
      "quality_of_education",
      "behaviour_and_attitudes",
      "personal_development",
      "effectiveness_of_leadership_and_management",
      "category_of_concern",
      "safeguarding_effective"
    ),
    names(oldfw)
  )
  old_hist <- if (nrow(oldfw) > 0L) {
    oldfw[, old_hist_cols, drop = FALSE]
  } else {
    data.frame()
  }

  history_panel <- htmltools::tagList(
    htmltools::tags$div(
      class = "ofsted-section",
      htmltools::tags$h3(
        class = "ofsted-h3",
        "All inspections \u2013 new framework"
      ),
      if (nrow(new_hist) > 0L) {
        gt::gt(new_hist)
      } else {
        htmltools::tags$p(
          "No inspections under the new framework found for this URN."
        )
      }
    ),
    htmltools::tags$div(
      class = "ofsted-section",
      htmltools::tags$h3(
        class = "ofsted-h3",
        "All inspections \u2013 previous framework"
      ),
      if (nrow(old_hist) > 0L) {
        gt::gt(old_hist)
      } else {
        htmltools::tags$p(
          "No inspections under the previous framework found for this URN."
        )
      }
    )
  )

  tabs <- list(
    "Latest Inspection" = latest_panel,
    "Inspection History" = history_panel
  )

  tab_buttons <- htmltools::tags$div(
    class = "ofsted-tabs-buttons",
    lapply(seq_along(tabs), function(i) {
      name <- names(tabs)[i]
      htmltools::tags$button(
        class = if (i == 1L) "ofsted-tab-btn active" else "ofsted-tab-btn",
        `data-tab` = name,
        name
      )
    })
  )

  tab_contents <- htmltools::tags$div(
    class = "ofsted-tabs-contents",
    lapply(seq_along(tabs), function(i) {
      name <- names(tabs)[i]
      htmltools::tags$div(
        class = if (i == 1L) {
          "ofsted-tab-content active"
        } else {
          "ofsted-tab-content"
        },
        `data-tab` = name,
        tabs[[i]]
      )
    })
  )

  tab_js <- shiny::tags$script(shiny::HTML(
    "
    (function() {
      function attachOfstedTabHandlers() {
        const buttons = document.querySelectorAll('.ofsted-tab-btn');
        if (!buttons.length) { setTimeout(attachOfstedTabHandlers, 50); return; }
        buttons.forEach(btn => {
          btn.addEventListener('click', function() {
            const target = this.dataset.tab;
            document.querySelectorAll('.ofsted-tab-btn').forEach(b => b.classList.remove('active'));
            document.querySelectorAll('.ofsted-tab-content').forEach(c => c.classList.remove('active'));
            this.classList.add('active');
            const el = document.querySelector(`.ofsted-tab-content[data-tab='${target}']`);
            if (el) el.classList.add('active');
          });
        });
      }
      attachOfstedTabHandlers();
    })();
    "
  ))

  tab_css <- shiny::tags$style(shiny::HTML(
    "
    .ofsted-tabs-buttons { display:flex; flex-wrap:wrap; gap:4px; margin: 12px 0 8px; }
    .ofsted-tab-btn { background:#f3f2f1; border:1px solid #b1b4b6; padding:6px 12px; cursor:pointer; font-weight:600; border-radius:3px; }
    .ofsted-tab-btn.active { background:#005ea5; color:#fff; border-color:#005ea5; }
    .ofsted-tab-btn:hover:not(.active) { background:#e1e1e1; }
    .ofsted-tab-content { display:none; padding:10px 0; }
    .ofsted-tab-content.active { display:block; }
    .ofsted-top-row { display:flex; flex-wrap:wrap; gap:16px; align-items:stretch; margin-bottom:12px; }
    .ofsted-inspection-date { background:#f3f2f1; border:1px solid #b1b4b6; padding:12px; border-radius:3px; min-width:240px; }
    .ofsted-label { color:#505a5f; font-weight:600; margin-bottom:4px; }
    .ofsted-date { font-size:1.125rem; font-weight:700; }
    .ofsted-safeguarding-panel { flex:1 1 280px; background:#f8f8f8; border:1px solid #b1b4b6; border-left-width:6px; border-radius:3px; padding:12px; }
    .ofsted-safeguarding-panel.met { border-left-color:#00703c; }
    .ofsted-safeguarding-panel.not-met { border-left-color:#d4351c; }
    .ofsted-safeguarding-title { font-weight:700; margin-bottom:4px; }
    .ofsted-safeguarding-value { font-size:1.05rem; }
    .ofsted-pill { display:inline-block; padding:2px 10px; border-radius:999px; font-weight:700; line-height:1.8; border:1px solid transparent; }
    .ofsted-exceptional     { background:#00703c; color:#fff; }
    .ofsted-strong          { background:#28a197; color:#fff; }
    .ofsted-expected        { background:#1d70b8; color:#fff; }
    .ofsted-needs-attention { background:#ffdd00; color:#0b0c0c; }
    .ofsted-urgent          { background:#d4351c; color:#fff; }
    .ofsted-unknown         { background:#f3f2f1; color:#0b0c0c; border-color:#b1b4b6; }
    .ofsted-legacy-outstanding { background:#00703c; color:#fff; }
    .ofsted-legacy-good        { background:#1d70b8; color:#fff; }
    .ofsted-legacy-ri          { background:#ffdd00; color:#0b0c0c; }
    .ofsted-legacy-inadequate  { background:#d4351c; color:#fff; }
    .ofsted-grades-table { width:100%; border-collapse:separate; border-spacing:0 6px; }
    .ofsted-grades-table th { text-align:left; padding:6px 10px; width:45%; color:#0b0c0c; font-weight:600; }
    .ofsted-grades-table td { padding:6px 10px; }
    .ofsted-h3 { margin-top:12px; margin-bottom:4px; font-size:1.1875rem; }
    .ofsted-note { color:#505a5f; margin-top:4px; }
    details.ofsted-details { border:1px solid #b1b4b6; border-radius:3px; background:#fff; }
    details.ofsted-details > summary { padding:10px 12px; cursor:pointer; list-style:none; font-weight:700; position:relative; }
    details.ofsted-details > summary::-webkit-details-marker { display:none; }
    details.ofsted-details[open] > summary { border-bottom:1px solid #b1b4b6; }
    .ofsted-details-body { padding:10px 12px; }
    .ofsted-details-body ul { margin:0 0 6px 20px; }
    .ofsted-source-hint { color:#505a5f; margin:4px 0 0; font-size:0.9rem; }
    .ofsted-root { margin-top: -32px; }
    "
  ))

  shinyGovstyle::gov_main_layout(
    tab_css,
    htmltools::tags$div(
      class = "ofsted-root",
      tab_buttons,
      tab_contents,
      tab_js
    )
  )
}

# --- Compact & Individual Scorecard Widgets -----------------------------------

#' Render Compact Ofsted Outcome Card Widget
#'
#' Generates a slim, card-based Ofsted outcome panel from a single-row data
#' frame with conditional top banners for Safeguarding (Not Met) and CoC.
#'
#' @param row Single-row `data.frame` containing Ofsted outcome fields.
#' @return An `htmltools::tags$div` element.
#' @export
widget_ofsted_slim_card <- function(row) {
  if (is.null(row) || nrow(row) == 0L) {
    return(htmltools::tags$div(
      class = "ofsted-slim-empty",
      htmltools::tags$p("No inspection records available.")
    ))
  }

  or_default <- function(a, b) {
    if (is.null(a) || length(a) == 0L || is.na(a[1])) b else a[1]
  }

  grade_pill <- function(value) {
    val <- trimws(as.character(or_default(value, "Unknown")))
    cls <- switch(
      tolower(val),
      "exceptional" = "ofsted-exceptional",
      "strong standard" = "ofsted-strong",
      "expected standard" = "ofsted-expected",
      "needs attention" = "ofsted-needs-attention",
      "urgent improvement" = "ofsted-urgent",
      "ofsted-unknown"
    )
    htmltools::tags$span(
      class = paste("ofsted-pill", cls),
      role = "text",
      `aria-label` = paste0("Grade: ", val),
      val
    )
  }

  safeguarding_val <- tolower(trimws(as.character(
    or_default(row$safeguarding_standards, "")
  )))
  is_sg_not_met <- safeguarding_val %in%
    c("not met", "no", "not effective", "false", "0")

  coc_raw <- or_default(row$coc, NA_character_)
  has_coc <- !is.na(coc_raw) &&
    nzchar(trimws(as.character(coc_raw))) &&
    tolower(trimws(as.character(coc_raw))) != "none"

  insp_date_raw <- or_default(row$inspection_date, NA)
  insp_date_str <- tryCatch(
    format(as.Date(insp_date_raw), "%d %B %Y"),
    error = function(e) {
      as.character(or_default(insp_date_raw, "Date unavailable"))
    }
  )

  banners <- list()
  if (is_sg_not_met) {
    banners <- append(
      banners,
      list(
        htmltools::tags$div(
          class = "ofsted-alert-banner",
          htmltools::tags$strong("Safeguarding: Not Met"),
          htmltools::tags$span(
            " \u2014 Safeguarding requirements do not meet the required standards."
          )
        )
      )
    )
  }
  if (has_coc) {
    banners <- append(
      banners,
      list(
        htmltools::tags$div(
          class = "ofsted-alert-banner",
          htmltools::tags$strong("Category of Concern: "),
          htmltools::tags$span(trimws(as.character(coc_raw)))
        )
      )
    )
  }

  judgements <- list(
    "Inclusion" = row$inclusion,
    "Curriculum & Teaching" = row$curriculum_and_teaching,
    "Achievement" = row$achievement,
    "Attendance & Behaviour" = row$attendance_and_behaviour,
    "Personal Development & Well-being" = row$personal_development_and_wellbeing,
    "Leadership & Governance" = row$leadership_and_governance
  )

  judgement_cards <- lapply(names(judgements), function(area_name) {
    htmltools::tags$div(
      class = "ofsted-subjudgement-card",
      htmltools::tags$div(class = "ofsted-card-label", area_name),
      htmltools::tags$div(
        class = "ofsted-card-value",
        grade_pill(judgements[[area_name]])
      )
    )
  })

  htmltools::tags$div(
    class = "ofsted-slim-container",
    if (length(banners) > 0L) htmltools::tagList(banners),
    htmltools::tags$div(
      class = "ofsted-slim-header",
      htmltools::tags$div(
        htmltools::tags$span(
          class = "ofsted-slim-date-label",
          "Inspection Date: "
        ),
        htmltools::tags$strong(insp_date_str)
      ),
      if (!is_sg_not_met) {
        htmltools::tags$div(
          class = "ofsted-safeguarding-met-tag",
          "Safeguarding: Met"
        )
      }
    ),
    htmltools::tags$div(class = "ofsted-judgements-grid", judgement_cards)
  )
}

#' Render Modern Report-Card Ofsted Scorecard Widget by URN
#'
#' Fetches the latest or publication-anchored graded inspection via
#' [db_ofsted_weekly_get_record()] and renders a 2-column scorecard.
#'
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar. Defaults to `NULL`.
#' @return A Shiny `tags$div` element, or `NULL` if no matching inspection exists.
#' @seealso [db_ofsted_weekly_get_record()], [widget_ofsted_shj_card()],
#'   [widget_ofsted_sj_card()]
#' @export
widget_ofsted_card <- function(urn, publication_date = NULL) {
  if (missing(urn) || is.null(urn) || is.na(urn)) {
    return(NULL)
  }

  df_ofsted <- db_ofsted_weekly_get_record(
    urn = urn,
    publication_date = publication_date
  )
  if (is.null(df_ofsted) || nrow(df_ofsted) == 0L) {
    return(NULL)
  }

  row <- df_ofsted[1, , drop = FALSE]

  sg_field <- if ("safeguarding_standards" %in% names(row)) {
    row$safeguarding_standards
  } else if ("safeguarding_effective" %in% names(row)) {
    row$safeguarding_effective
  } else {
    NA_character_
  }

  has_safeguarding <- !is.na(sg_field) && nzchar(trimws(as.character(sg_field)))
  sg_val <- if (has_safeguarding) trimws(as.character(sg_field)) else ""
  sg_bg <- if (grepl("not met|no", tolower(sg_val))) "#d4351c" else "#00703c"

  coc_field <- if ("coc" %in% names(row)) {
    row$coc
  } else if ("category_of_concern" %in% names(row)) {
    row$category_of_concern
  } else {
    NA_character_
  }

  has_coc <- !is.na(coc_field) &&
    nzchar(trimws(as.character(coc_field))) &&
    !grepl("^none$|^no category", tolower(trimws(as.character(coc_field))))

  insp_date <- if (
    "inspection_date" %in% names(row) && !is.na(row$inspection_date)
  ) {
    row$inspection_date
  } else if (
    "publication_date" %in% names(row) && !is.na(row$publication_date)
  ) {
    row$publication_date
  } else {
    NA
  }

  shiny::tags$div(
    style = "border: 1px solid #b1b4b6; border-radius: 4px; background-color: #ffffff; margin-top: 4px; overflow: hidden;",
    shiny::tags$div(
      style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 8px; padding: 10px 16px; background-color: #f3f2f1; border-bottom: 1px solid #dcdcdc;",
      shiny::tags$div(
        style = "font-size: 14px; color: #505a5f;",
        if (!is.na(insp_date)) {
          shiny::tagList(
            "Inspection Date: ",
            shiny::tags$strong(
              style = "color: #0b0c0c;",
              format(as.Date(insp_date), "%d %B %Y")
            )
          )
        }
      ),
      shiny::tags$div(
        style = "display: flex; align-items: center; gap: 10px;",
        if (has_coc) {
          shiny::tags$span(
            style = "background-color: #fdf2f2; color: #d4351c; border: 1px solid #d4351c; padding: 3px 10px; border-radius: 3px; font-size: 12px; font-weight: 700; letter-spacing: 0.3px;",
            glue::glue("Category of Concern: {coc_field}")
          )
        },
        if (has_safeguarding) {
          shiny::tags$span(
            style = paste0(
              "background-color: ",
              sg_bg,
              "; color: #ffffff; padding: 4px 12px; border-radius: 3px; font-size: 12px; font-weight: bold; letter-spacing: 0.3px;"
            ),
            glue::glue("Safeguarding: {sg_val}")
          )
        }
      )
    ),
    shiny::tags$div(
      style = "display: grid; grid-template-columns: 1fr 1fr; gap: 12px; padding: 14px;",
      .ofsted_metric_tile("Inclusion", row$inclusion),
      .ofsted_metric_tile("Curriculum & Teaching", row$curriculum_and_teaching),
      .ofsted_metric_tile("Achievement", row$achievement),
      .ofsted_metric_tile(
        "Attendance & Behaviour",
        row$attendance_and_behaviour
      ),
      .ofsted_metric_tile(
        "Personal Development & Well-being",
        row$personal_development_and_wellbeing
      ),
      .ofsted_metric_tile(
        "Leadership & Governance",
        row$leadership_and_governance
      )
    )
  )
}

#' Render Ofsted Single Headline Judgement (SHJ) Widget by URN
#'
#' Fetches the latest or publication-anchored SHJ record via
#' [db_ofsted_weekly_get_shj_inspection()] and renders an overall effectiveness card.
#'
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar. Defaults to `NULL`.
#' @return A Shiny `tags$div` element, or `NULL` if no matching inspection exists.
#' @seealso [db_ofsted_weekly_get_shj_inspection()], [widget_ofsted_card()]
#' @export
widget_ofsted_shj_card <- function(urn, publication_date = NULL) {
  if (missing(urn) || is.null(urn) || is.na(urn)) {
    return(NULL)
  }

  df <- db_ofsted_weekly_get_shj_inspection(
    urn = urn,
    publication_date = publication_date
  )
  if (is.null(df) || nrow(df) == 0L) {
    return(NULL)
  }
  row <- df[1, , drop = FALSE]

  has_sg <- "safeguarding_effective" %in%
    names(row) &&
    !is.null(row$safeguarding_effective) &&
    !is.na(row$safeguarding_effective) &&
    nzchar(trimws(as.character(row$safeguarding_effective)))
  sg_val <- if (has_sg) trimws(as.character(row$safeguarding_effective)) else ""
  sg_bg <- if (grepl("no|not", tolower(sg_val))) "#d4351c" else "#00703c"

  has_coc <- "category_of_concern" %in%
    names(row) &&
    !is.null(row$category_of_concern) &&
    !is.na(row$category_of_concern) &&
    nzchar(trimws(as.character(row$category_of_concern))) &&
    !grepl(
      "^none$|^no category",
      tolower(trimws(as.character(row$category_of_concern)))
    )

  insp_date <- if (
    "inspection_date" %in% names(row) && !is.na(row$inspection_date)
  ) {
    row$inspection_date
  } else if ("published_date" %in% names(row) && !is.na(row$published_date)) {
    row$published_date
  } else {
    NA
  }

  overall_eff <- if ("overall_effectiveness" %in% names(row)) {
    row$overall_effectiveness
  } else {
    NA_character_
  }

  shiny::tags$div(
    style = "border: 1px solid #b1b4b6; border-radius: 4px; background-color: #ffffff; margin-top: 4px; overflow: hidden;",
    shiny::tags$div(
      style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 8px; padding: 10px 16px; background-color: #f3f2f1; border-bottom: 1px solid #dcdcdc;",
      shiny::tags$div(
        style = "font-size: 14px; color: #505a5f;",
        if (!is.na(insp_date)) {
          shiny::tagList(
            "Inspection Date: ",
            shiny::tags$strong(
              style = "color: #0b0c0c;",
              format(as.Date(insp_date), "%d %B %Y")
            )
          )
        }
      ),
      shiny::tags$div(
        style = "display: flex; align-items: center; gap: 10px;",
        if (has_coc) {
          shiny::tags$span(
            style = "background-color: #fdf2f2; color: #d4351c; border: 1px solid #d4351c; padding: 3px 10px; border-radius: 3px; font-size: 12px; font-weight: 700; letter-spacing: 0.3px;",
            glue::glue("Category of Concern: {row$category_of_concern}")
          )
        },
        if (has_sg) {
          shiny::tags$span(
            style = paste0(
              "background-color: ",
              sg_bg,
              "; color: #ffffff; padding: 4px 12px; border-radius: 3px; font-size: 12px; font-weight: bold; letter-spacing: 0.3px;"
            ),
            glue::glue("Safeguarding: {sg_val}")
          )
        }
      )
    ),
    shiny::tags$div(
      style = "padding: 16px; background-color: #ffffff;",
      shiny::tags$div(
        style = "background-color: #f8f8f8; border: 1px solid #e2e2e2; border-radius: 4px; padding: 14px 18px; display: flex; align-items: center; justify-content: space-between;",
        shiny::tags$span(
          style = "font-size: 15px; font-weight: 600; color: #0b0c0c;",
          "Overall Effectiveness"
        ),
        shiny::tags$div(.ofsted_4point_badge(overall_eff))
      )
    )
  )
}

#' Render Ofsted Sub-Judgements (SJ) Widget by URN
#'
#' Fetches the latest or publication-anchored pre-09/25 4 sub-judgements record
#' via [db_ofsted_weekly_get_sj_inspection()] and renders a 2x2 scorecard grid.
#'
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar. Defaults to `NULL`.
#' @return A Shiny `tags$div` element, or `NULL` if no matching inspection exists.
#' @seealso [db_ofsted_weekly_get_sj_inspection()], [widget_ofsted_card()]
#' @export
widget_ofsted_sj_card <- function(urn, publication_date = NULL) {
  if (missing(urn) || is.null(urn) || is.na(urn)) {
    return(NULL)
  }

  df <- db_ofsted_weekly_get_sj_inspection(
    urn = urn,
    publication_date = publication_date
  )
  if (is.null(df) || nrow(df) == 0L) {
    return(NULL)
  }
  row <- df[1, , drop = FALSE]

  has_sg <- "safeguarding_effective" %in%
    names(row) &&
    !is.null(row$safeguarding_effective) &&
    !is.na(row$safeguarding_effective) &&
    nzchar(trimws(as.character(row$safeguarding_effective)))
  sg_val <- if (has_sg) trimws(as.character(row$safeguarding_effective)) else ""
  sg_bg <- if (grepl("no|not", tolower(sg_val))) "#d4351c" else "#00703c"

  has_coc <- "category_of_concern" %in%
    names(row) &&
    !is.null(row$category_of_concern) &&
    !is.na(row$category_of_concern) &&
    nzchar(trimws(as.character(row$category_of_concern))) &&
    !grepl(
      "^none$|^no category",
      tolower(trimws(as.character(row$category_of_concern)))
    )

  insp_date <- if (
    "inspection_date" %in% names(row) && !is.na(row$inspection_date)
  ) {
    row$inspection_date
  } else if ("published_date" %in% names(row) && !is.na(row$published_date)) {
    row$published_date
  } else {
    NA
  }

  leadership_val <- if (
    "effectiveness_of_leadership_and_management" %in% names(row)
  ) {
    row$effectiveness_of_leadership_and_management
  } else if ("leadership_and_management" %in% names(row)) {
    row$leadership_and_management
  } else {
    NA_character_
  }

  shiny::tags$div(
    style = "border: 1px solid #b1b4b6; border-radius: 4px; background-color: #ffffff; margin-top: 4px; overflow: hidden;",
    shiny::tags$div(
      style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 8px; padding: 10px 16px; background-color: #f3f2f1; border-bottom: 1px solid #dcdcdc;",
      shiny::tags$div(
        style = "font-size: 14px; color: #505a5f;",
        if (!is.na(insp_date)) {
          shiny::tagList(
            "Inspection Date: ",
            shiny::tags$strong(
              style = "color: #0b0c0c;",
              format(as.Date(insp_date), "%d %B %Y")
            )
          )
        }
      ),
      shiny::tags$div(
        style = "display: flex; align-items: center; gap: 10px;",
        if (has_coc) {
          shiny::tags$span(
            style = "background-color: #fdf2f2; color: #d4351c; border: 1px solid #d4351c; padding: 3px 10px; border-radius: 3px; font-size: 12px; font-weight: 700; letter-spacing: 0.3px;",
            glue::glue("Category of Concern: {row$category_of_concern}")
          )
        },
        if (has_sg) {
          shiny::tags$span(
            style = paste0(
              "background-color: ",
              sg_bg,
              "; color: #ffffff; padding: 4px 12px; border-radius: 3px; font-size: 12px; font-weight: bold; letter-spacing: 0.3px;"
            ),
            glue::glue("Safeguarding: {sg_val}")
          )
        }
      )
    ),
    shiny::tags$div(
      style = "display: grid; grid-template-columns: 1fr 1fr; gap: 12px; padding: 14px;",
      .ofsted_metric_tile(
        "Quality of Education",
        row$quality_of_education,
        is_four_point = TRUE
      ),
      .ofsted_metric_tile(
        "Behaviour & Attitudes",
        row$behaviour_and_attitudes,
        is_four_point = TRUE
      ),
      .ofsted_metric_tile(
        "Personal Development",
        row$personal_development,
        is_four_point = TRUE
      ),
      .ofsted_metric_tile(
        "Leadership & Management",
        leadership_val,
        is_four_point = TRUE
      )
    )
  )
}
