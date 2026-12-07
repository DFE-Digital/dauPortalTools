# ==============================================================================
# File: R/deprecated-ui.R
# Purpose: Backward-compatibility wrappers for renamed panel, UI, and widget functions
#
# Rule: Only place retired function names in this file. Never add a stub whose
# name still exists in R/panel-*.R, R/ui-*.R, or R/widget-*.R.
# ==============================================================================

# ------------------------------------------------------------------------------
# Legacy Panel Functions (Migrated to R/panel-*.R)
# ------------------------------------------------------------------------------

#' Legacy Publications Directory Panel UI (Deprecated)
#' @description Deprecated wrapper for [panel_publications_ui()].
#' @param id Character scalar. Module namespace identifier.
#' @param title Character scalar. Tab label.
#' @param value Character scalar. Tab value identifier.
#' @export
ui_publication_panel <- function(
  id = "publication_panel",
  title = "DAU Publications",
  value = "publication_panel"
) {
  .Deprecated(
    new = "panel_publications_ui",
    package = "dauPortalTools",
    msg = "ui_publication_panel() is deprecated; use panel_publications_ui() instead."
  )
  panel_publications_ui(id = id, title = title, value = value)
}

#' Legacy Publications Directory Panel Server (Deprecated)
#' @description Deprecated wrapper for [panel_publications_server()].
#' @param id Character scalar. Module namespace identifier.
#' @param refresh_trigger Optional reactive refresh trigger.
#' @export
server_publication_panel <- function(
  id = "publication_panel",
  refresh_trigger = NULL
) {
  .Deprecated(
    new = "panel_publications_server",
    package = "dauPortalTools",
    msg = "server_publication_panel() is deprecated; use panel_publications_server() instead."
  )
  panel_publications_server(id = id, refresh_trigger = refresh_trigger)
}

#' Legacy User Administration Panel UI (Deprecated)
#' @description Deprecated wrapper for [panel_user_admin_ui()].
#' @param id Character scalar. Module namespace identifier.
#' @export
ui_portal_user_admin <- function(id) {
  .Deprecated(
    new = "panel_user_admin_ui",
    package = "dauPortalTools",
    msg = "ui_portal_user_admin() is deprecated; use panel_user_admin_ui() instead."
  )
  panel_user_admin_ui(id = id)
}

#' Legacy User Administration Panel Server (Deprecated)
#' @description Deprecated wrapper for [panel_user_admin_server()].
#' @param id Character scalar. Module namespace identifier.
#' @export
server_portal_user_admin <- function(id) {
  .Deprecated(
    new = "panel_user_admin_server",
    package = "dauPortalTools",
    msg = "server_portal_user_admin() is deprecated; use panel_user_admin_server() instead."
  )
  panel_user_admin_server(id = id)
}

#' Legacy Role Edit Modal Dialog (Deprecated)
#' @description Deprecated wrapper; role editing is now internal to [panel_user_admin_server()].
#' @param ns Namespace function.
#' @param selected Single-row `data.frame` with `user_id`, `username`, `role_id`.
#' @export
ui_role_edit_modal <- function(ns, selected) {
  .Deprecated(
    new = "panel_user_admin_server",
    package = "dauPortalTools",
    msg = "ui_role_edit_modal() is deprecated; use panel_user_admin_ui() / panel_user_admin_server() instead."
  )
  .panel_user_admin_role_modal(ns = ns, selected = selected)
}

#' Legacy Global Quality Issues Panel UI (Deprecated)
#' @description Deprecated wrapper for [panel_quality_ui()].
#' @param id Character scalar. Module namespace identifier.
#' @export
ui_quality_wrapper <- function(id) {
  .Deprecated(
    new = "panel_quality_ui",
    package = "dauPortalTools",
    msg = "ui_quality_wrapper() is deprecated; use panel_quality_ui() instead."
  )
  panel_quality_ui(id = id)
}

#' Legacy Global Quality Issues Panel Server (Deprecated)
#' @description Deprecated wrapper for [panel_quality_server()].
#' @param id Character scalar. Module namespace identifier.
#' @param app_id Optional integer scalar. Application ID scope.
#' @export
server_quality_wrapper <- function(id, app_id = NULL) {
  .Deprecated(
    new = "panel_quality_server",
    package = "dauPortalTools",
    msg = "server_quality_wrapper() is deprecated; use panel_quality_server() instead."
  )
  panel_quality_server(id = id, app_id = app_id)
}

# ------------------------------------------------------------------------------
# Legacy App UI Elements (Migrated to R/ui-*.R)
# ------------------------------------------------------------------------------

#' Legacy Environment Banner (Deprecated)
#' @description Deprecated wrapper for [ui_chrome_env_banner()].
#' @param env Character scalar. Environment name.
#' @export
ui_environment_banner <- function(
  env = Sys.getenv("R_CONFIG_ACTIVE", "default")
) {
  .Deprecated(
    new = "ui_chrome_env_banner",
    package = "dauPortalTools",
    msg = "ui_environment_banner() is deprecated; use ui_chrome_env_banner() instead."
  )
  ui_chrome_env_banner(env = env)
}

#' Legacy Environment Status Badge (Deprecated)
#' @description Deprecated wrapper for [ui_chrome_env_badge()].
#' @param env Character scalar. Environment name.
#' @export
utils_format_env_status <- function(
  env = Sys.getenv("R_CONFIG_ACTIVE", "default")
) {
  .Deprecated(
    new = "ui_chrome_env_badge",
    package = "dauPortalTools",
    msg = "utils_format_env_status() is deprecated; use ui_chrome_env_badge() instead."
  )
  ui_chrome_env_badge(env = env)
}

#' Legacy News Feed Card (Deprecated)
#' @description Deprecated wrapper for [ui_chrome_news_feed()].
#' @export
ui_show_news <- function() {
  .Deprecated(
    new = "ui_chrome_news_feed",
    package = "dauPortalTools",
    msg = "ui_show_news() is deprecated; use ui_chrome_news_feed() instead."
  )
  ui_chrome_news_feed()
}

#' Legacy Shiny Link Helper (Deprecated)
#' @description Deprecated wrapper for [ui_chrome_link()].
#' @param url Character scalar. Target URL.
#' @param text Character scalar. Link text.
#' @param target Character scalar. Anchor target.
#' @export
make_shiny_link <- function(url, text, target = "_blank") {
  .Deprecated(
    new = "ui_chrome_link",
    package = "dauPortalTools",
    msg = "make_shiny_link() is deprecated; use ui_chrome_link() instead."
  )
  ui_chrome_link(url = url, text = text, target = target)
}

#' Legacy Multiple Shiny Links Helper (Deprecated)
#' @description Deprecated wrapper for [ui_chrome_links()].
#' @param urls Named character vector of URLs.
#' @export
make_shiny_links <- function(urls) {
  .Deprecated(
    new = "ui_chrome_links",
    package = "dauPortalTools",
    msg = "make_shiny_links() is deprecated; use ui_chrome_links() instead."
  )
  ui_chrome_links(urls = urls)
}

#' Legacy Split Date Input (Deprecated)
#' @description Deprecated wrapper for [ui_inputs_date()].
#' @param field Character scalar. Base input ID.
#' @param label Character scalar. Field label.
#' @param value Date or coercible scalar.
#' @export
ui_date_input <- function(field, label, value = NA) {
  .Deprecated(
    new = "ui_inputs_date",
    package = "dauPortalTools",
    msg = "ui_date_input() is deprecated; use ui_inputs_date() instead."
  )
  ui_inputs_date(field = field, label = label, value = value)
}

#' Legacy CSV Download Handler Button (Deprecated)
#' @description Deprecated wrapper for [ui_inputs_download_csv()].
#' @param df A `data.frame` or reactive returning one.
#' @param file_label1 Character scalar. Primary filename label.
#' @param file_label2 Optional character scalar. Secondary filename label.
#' @export
download_handler <- function(df, file_label1, file_label2 = NULL) {
  .Deprecated(
    new = "ui_inputs_download_csv",
    package = "dauPortalTools",
    msg = "download_handler() is deprecated; use ui_inputs_download_csv() instead."
  )
  ui_inputs_download_csv(
    df = df,
    file_label1 = file_label1,
    file_label2 = file_label2
  )
}

#' Legacy Publication Card (Deprecated)
#' @description Deprecated wrapper for [ui_pub_card()].
#' @param pub_id Integer scalar. Publication ID.
#' @param session Active Shiny session.
#' @export
render_publication_card <- function(
  pub_id,
  session = shiny::getDefaultReactiveDomain()
) {
  .Deprecated(
    new = "ui_pub_card",
    package = "dauPortalTools",
    msg = "render_publication_card() is deprecated; use ui_pub_card() instead."
  )
  ui_pub_card(pub_id = pub_id, session = session)
}

#' Legacy Publication Cards Grid (Deprecated)
#' @description Deprecated wrapper for [ui_pub_cards()].
#' @param pubs Data frame with `pub_id` column, list, or vector of IDs.
#' @param width Column width.
#' @param session Active Shiny session.
#' @export
render_publication_cards <- function(
  pubs,
  width = 1 / 2,
  session = shiny::getDefaultReactiveDomain()
) {
  .Deprecated(
    new = "ui_pub_cards",
    package = "dauPortalTools",
    msg = "render_publication_cards() is deprecated; use ui_pub_cards() instead."
  )
  ui_pub_cards(pubs = pubs, width = width, session = session)
}

#' Legacy Random Publication Cards (Deprecated)
#' @description Deprecated wrapper for [ui_pub_random()].
#' @param n Integer scalar. Number of cards.
#' @param session Active Shiny session.
#' @export
render_random_publications <- function(
  n = 2L,
  session = shiny::getDefaultReactiveDomain()
) {
  .Deprecated(
    new = "ui_pub_random",
    package = "dauPortalTools",
    msg = "render_random_publications() is deprecated; use ui_pub_random() instead."
  )
  ui_pub_random(n = n, session = session)
}

#' Legacy Random Publication Cards by Type (Deprecated)
#' @description Deprecated wrapper for [ui_pub_random_by_type()].
#' @param data_type Integer `type_id` or character `type_name`.
#' @param n Integer scalar. Number of cards.
#' @param session Active Shiny session.
#' @export
render_random_publications_by_type <- function(
  data_type,
  n = 2L,
  session = shiny::getDefaultReactiveDomain()
) {
  .Deprecated(
    new = "ui_pub_random_by_type",
    package = "dauPortalTools",
    msg = "render_random_publications_by_type() is deprecated; use ui_pub_random_by_type() instead."
  )
  ui_pub_random_by_type(data_type = data_type, n = n, session = session)
}

#' Legacy RISE U Summary Cards (Deprecated)
#' @description Deprecated wrapper for [ui_ru_summary()].
#' @param db_get_query Deprecated. Ignored.
#' @export
ru_render_summary <- function(db_get_query = utils_db_get_query) {
  .Deprecated(
    new = "ui_ru_summary",
    package = "dauPortalTools",
    msg = "ru_render_summary() is deprecated; use ui_ru_summary() instead."
  )
  ui_ru_summary()
}

#' Legacy RISE U Portal Health UI (Deprecated)
#' @description Deprecated wrapper for [ui_ru_health_ui()].
#' @param id Character scalar. Module namespace ID.
#' @export
ru_portal_health_ui <- function(id) {
  .Deprecated(
    new = "ui_ru_health_ui",
    package = "dauPortalTools",
    msg = "ru_portal_health_ui() is deprecated; use ui_ru_health_ui() instead."
  )
  ui_ru_health_ui(id = id)
}

#' Legacy RISE U Portal Health Server (Deprecated)
#' @description Deprecated wrapper for [ui_ru_health_server()].
#' @param id Character scalar. Module namespace ID.
#' @export
ru_portal_health_server <- function(id) {
  .Deprecated(
    new = "ui_ru_health_server",
    package = "dauPortalTools",
    msg = "ru_portal_health_server() is deprecated; use ui_ru_health_server() instead."
  )
  ui_ru_health_server(id = id)
}

#' Legacy RISE U Hub Select Input (Deprecated)
#' @description Deprecated wrapper for [ui_ru_filter_hub()].
#' @param id Character scalar. Input ID.
#' @param label Character scalar. Input label.
#' @param include_all Logical scalar. Prepend all option.
#' @export
ui_filter_hub_select <- function(
  id,
  label = "Select Hub Framework:",
  include_all = TRUE
) {
  .Deprecated(
    new = "ui_ru_filter_hub",
    package = "dauPortalTools",
    msg = "ui_filter_hub_select() is deprecated; use ui_ru_filter_hub() instead."
  )
  ui_ru_filter_hub(id = id, label = label, include_all = include_all)
}

#' Legacy RISE U Event Type Select Input (Deprecated)
#' @description Deprecated wrapper for [ui_ru_filter_event_type()].
#' @param id Character scalar. Input ID.
#' @param label Character scalar. Input label.
#' @export
ui_filter_event_type_select <- function(
  id,
  label = "Select Event Interaction Category:"
) {
  .Deprecated(
    new = "ui_ru_filter_event_type",
    package = "dauPortalTools",
    msg = "ui_filter_event_type_select() is deprecated; use ui_ru_filter_event_type() instead."
  )
  ui_ru_filter_event_type(id = id, label = label)
}

#' Legacy RISE U Event Sub-Variety Select Input (Deprecated)
#' @description Deprecated wrapper for [ui_ru_filter_event_sub_variety()].
#' @param id Character scalar. Input ID.
#' @param label Character scalar. Input label.
#' @export
ui_filter_event_sub_variety_select <- function(
  id,
  label = "Event Cohort / Sub-Variety:"
) {
  .Deprecated(
    new = "ui_ru_filter_event_sub_variety",
    package = "dauPortalTools",
    msg = "ui_filter_event_sub_variety_select() is deprecated; use ui_ru_filter_event_sub_variety() instead."
  )
  ui_ru_filter_event_sub_variety(id = id, label = label)
}

#' Legacy Warning Notice Summary Cards (Deprecated)
#' @description Deprecated wrapper for [ui_wn_summary()].
#' @param region Optional character scalar. Region filter.
#' @export
wn_render_summary <- function(region = NULL) {
  .Deprecated(
    new = "ui_wn_summary",
    package = "dauPortalTools",
    msg = "wn_render_summary() is deprecated; use ui_wn_summary() instead."
  )
  ui_wn_summary(region = region)
}

#' Legacy Warning Notice Status & Type Charts (Deprecated)
#' @description Deprecated wrapper for [ui_wn_status_type_charts()].
#' @param region Optional character scalar. Region filter.
#' @export
wn_render_status_type_charts <- function(region = NULL) {
  .Deprecated(
    new = "ui_wn_status_type_charts",
    package = "dauPortalTools",
    msg = "wn_render_status_type_charts() is deprecated; use ui_wn_status_type_charts() instead."
  )
  ui_wn_status_type_charts(region = region)
}

#' Legacy Significant Change Summary Cards (Deprecated)
#' @description Deprecated wrapper for [ui_sc_summary()].
#' @param user Optional integer `user_id` or character username.
#' @export
sc_render_summary <- function(user = NULL) {
  .Deprecated(
    new = "ui_sc_summary",
    package = "dauPortalTools",
    msg = "sc_render_summary() is deprecated; use ui_sc_summary() instead."
  )
  ui_sc_summary(user = user)
}

# ------------------------------------------------------------------------------
# Legacy Record & Entity Widgets (Migrated to R/widget-*.R)
# ------------------------------------------------------------------------------

#' Legacy Audit Metadata Banner (Deprecated)
#' @description Deprecated wrapper for [widget_audit_banner()].
#' @param cuid Optional creator user ID or email.
#' @param cdate Optional creation timestamp.
#' @param euid Optional last editor user ID or email.
#' @param edate Optional last edit timestamp.
#' @param session Optional Shiny session.
#' @export
ui_render_record_metadata_banner <- function(
  cuid = NULL,
  cdate = NULL,
  euid = NULL,
  edate = NULL,
  session = NULL
) {
  .Deprecated(
    new = "widget_audit_banner",
    package = "dauPortalTools",
    msg = "ui_render_record_metadata_banner() is deprecated; use widget_audit_banner() instead."
  )
  widget_audit_banner(
    cuid = cuid,
    cdate = cdate,
    euid = euid,
    edate = edate,
    session = session
  )
}

#' Legacy Audit User Badge (Deprecated)
#' @description Deprecated wrapper for [widget_audit_user_badge()].
#' @param user_id Integer or character user identifier.
#' @param session Optional Shiny session.
#' @export
ui_audit_user_badge <- function(user_id, session = NULL) {
  .Deprecated(
    new = "widget_audit_user_badge",
    package = "dauPortalTools",
    msg = "ui_audit_user_badge() is deprecated; use widget_audit_user_badge() instead."
  )
  widget_audit_user_badge(user_id = user_id, session = session)
}

#' Legacy Record Quality Table UI (Deprecated)
#' @description Deprecated wrapper for [widget_quality_record_ui()].
#' @param id Character scalar. Module namespace ID.
#' @export
ui_quality_record_table <- function(id) {
  .Deprecated(
    new = "widget_quality_record_ui",
    package = "dauPortalTools",
    msg = "ui_quality_record_table() is deprecated; use widget_quality_record_ui() instead."
  )
  widget_quality_record_ui(id = id)
}

#' Legacy Record Quality Table Server (Deprecated)
#' @description Deprecated wrapper for [widget_quality_record_server()].
#' @param id Character scalar. Module namespace ID.
#' @param record_id Reactive or scalar record ID.
#' @export
server_quality_record_table <- function(id, record_id) {
  .Deprecated(
    new = "widget_quality_record_server",
    package = "dauPortalTools",
    msg = "server_quality_record_table() is deprecated; use widget_quality_record_server() instead."
  )
  widget_quality_record_server(id = id, record_id = record_id)
}

#' Legacy School Overview Widget (Deprecated)
#' @description Deprecated wrapper for [widget_overview_school()].
#' @param urn Numeric or character URN.
#' @param id Character container ID.
#' @export
school_render_overview <- function(
  urn,
  id = paste0("school_overview_", urn)
) {
  .Deprecated(
    new = "widget_overview_school",
    package = "dauPortalTools",
    msg = "school_render_overview() is deprecated; use widget_overview_school() instead."
  )
  widget_overview_school(urn = urn, id = id)
}

#' Legacy Trust Overview Widget (Deprecated)
#' @description Deprecated wrapper for [widget_overview_trust()].
#' @param urn Optional school URN.
#' @param trust_id Optional trust ID.
#' @export
trust_render_overview <- function(urn = NULL, trust_id = NULL) {
  .Deprecated(
    new = "widget_overview_trust",
    package = "dauPortalTools",
    msg = "trust_render_overview() is deprecated; use widget_overview_trust() instead."
  )
  widget_overview_trust(urn = urn, trust_id = trust_id)
}

#' Legacy Parent Entity Overview Widget (Deprecated)
#' @description Deprecated wrapper for [widget_overview_entity()].
#' @param entity_type Character scalar (`"trust"`, `"la"`, or `"diocese"`).
#' @param entity_id Character or numeric entity code.
#' @param id Character container ID.
#' @export
entity_render_overview <- function(
  entity_type = c("trust", "la", "diocese"),
  entity_id,
  id = paste0("entity_overview_", entity_type[1], "_", entity_id)
) {
  .Deprecated(
    new = "widget_overview_entity",
    package = "dauPortalTools",
    msg = "entity_render_overview() is deprecated; use widget_overview_entity() instead."
  )
  widget_overview_entity(
    entity_type = entity_type,
    entity_id = entity_id,
    id = id
  )
}

#' Legacy School Ofsted History Panel (Deprecated)
#' @description Deprecated wrapper for [widget_ofsted_history()].
#' @param urn Numeric or character school URN.
#' @export
ui_school_ofsted_history <- function(urn) {
  .Deprecated(
    new = "widget_ofsted_history",
    package = "dauPortalTools",
    msg = "ui_school_ofsted_history() is deprecated; use widget_ofsted_history() instead."
  )
  widget_ofsted_history(urn = urn)
}

#' Legacy Compact Ofsted Panel (Deprecated)
#' @description Deprecated wrapper for [widget_ofsted_slim_card()].
#' @param row Single-row `data.frame` of Ofsted outcome fields.
#' @export
render_slim_ofsted_panel <- function(row) {
  .Deprecated(
    new = "widget_ofsted_slim_card",
    package = "dauPortalTools",
    msg = "render_slim_ofsted_panel() is deprecated; use widget_ofsted_slim_card() instead."
  )
  widget_ofsted_slim_card(row = row)
}

#' Legacy Modern Ofsted Inspection Card (Deprecated)
#' @description Deprecated wrapper for [widget_ofsted_card()].
#' @param urn Numeric or character URN.
#' @param publication_date Optional publication date.
#' @export
render_ofsted_inspection_card <- function(urn, publication_date = NULL) {
  .Deprecated(
    new = "widget_ofsted_card",
    package = "dauPortalTools",
    msg = "render_ofsted_inspection_card() is deprecated; use widget_ofsted_card() instead."
  )
  widget_ofsted_card(urn = urn, publication_date = publication_date)
}

#' Legacy Ofsted SHJ Card (Deprecated)
#' @description Deprecated wrapper for [widget_ofsted_shj_card()].
#' @param urn Numeric or character URN.
#' @param publication_date Optional publication date.
#' @export
render_ofsted_shj_card <- function(urn, publication_date = NULL) {
  .Deprecated(
    new = "widget_ofsted_shj_card",
    package = "dauPortalTools",
    msg = "render_ofsted_shj_card() is deprecated; use widget_ofsted_shj_card() instead."
  )
  widget_ofsted_shj_card(urn = urn, publication_date = publication_date)
}

#' Legacy Ofsted SJ Card (Deprecated)
#' @description Deprecated wrapper for [widget_ofsted_sj_card()].
#' @param urn Numeric or character URN.
#' @param publication_date Optional publication date.
#' @export
render_ofsted_sj_card <- function(urn, publication_date = NULL) {
  .Deprecated(
    new = "widget_ofsted_sj_card",
    package = "dauPortalTools",
    msg = "render_ofsted_sj_card() is deprecated; use widget_ofsted_sj_card() instead."
  )
  widget_ofsted_sj_card(urn = urn, publication_date = publication_date)
}

#' Legacy Timeline Data Fetcher (Deprecated)
#' @description Deprecated wrapper for [widget_timeline_get_data()].
#' @param type Entity type (`'School'`, `'Trust'`, `'Diocese'`, or `'LA'`).
#' @param id Entity identifier.
#' @export
get_timeline_data <- function(type, id) {
  .Deprecated(
    new = "widget_timeline_get_data",
    package = "dauPortalTools",
    msg = "get_timeline_data() is deprecated; use widget_timeline_get_data() instead."
  )
  widget_timeline_get_data(type = type, id = id)
}

#' Legacy Timeline Card Formatter (Deprecated)
#' @description Deprecated wrapper for [widget_timeline_build_cards()].
#' @param df Timeline data frame.
#' @export
build_timeline_cards <- function(df) {
  .Deprecated(
    new = "widget_timeline_build_cards",
    package = "dauPortalTools",
    msg = "build_timeline_cards() is deprecated; use widget_timeline_build_cards() instead."
  )
  widget_timeline_build_cards(df = df)
}

#' Legacy Timeline CSV Exporter (Deprecated)
#' @description Deprecated wrapper for [widget_timeline_export()].
#' @param df Timeline data frame.
#' @param file Target CSV path.
#' @export
export_timeline_data <- function(df, file) {
  .Deprecated(
    new = "widget_timeline_export",
    package = "dauPortalTools",
    msg = "export_timeline_data() is deprecated; use widget_timeline_export() instead."
  )
  widget_timeline_export(df = df, file = file)
}

#' Legacy Timeline Card Wrapper UI (Deprecated)
#' @description Deprecated wrapper for [widget_timeline_ui()].
#' @param id Shiny namespace ID.
#' @export
render_timeline_card <- function(id) {
  .Deprecated(
    new = "widget_timeline_ui",
    package = "dauPortalTools",
    msg = "render_timeline_card() is deprecated; use widget_timeline_ui() instead."
  )
  widget_timeline_ui(id = id)
}

#' Legacy Timeline Items Renderer (Deprecated)
#' @description Deprecated wrapper for [widget_timeline_items()].
#' @param cards Formatted timeline data frame.
#' @export
render_timeline_items <- function(cards) {
  .Deprecated(
    new = "widget_timeline_items",
    package = "dauPortalTools",
    msg = "render_timeline_items() is deprecated; use widget_timeline_items() instead."
  )
  widget_timeline_items(cards = cards)
}

#' Legacy Timeline Module Server (Deprecated)
#' @description Deprecated wrapper for [widget_timeline_server()].
#' @param id Shiny namespace ID.
#' @param target Reactive returning `list(type = ..., id = ...)`.
#' @export
server_timeline_module <- function(id, target) {
  .Deprecated(
    new = "widget_timeline_server",
    package = "dauPortalTools",
    msg = "server_timeline_module() is deprecated; use widget_timeline_server() instead."
  )
  widget_timeline_server(id = id, target = target)
}

#' Legacy School Timeline UI (Deprecated)
#' @description Deprecated wrapper routing to [widget_timeline_ui()].
#' @param id Shiny namespace ID.
#' @export
ui_school_timeline_ui <- function(id) {
  .Deprecated(
    new = "widget_timeline_ui",
    package = "dauPortalTools",
    msg = "ui_school_timeline_ui() is deprecated; use widget_timeline_ui() instead."
  )
  widget_timeline_ui(id = id)
}

#' Legacy School Timeline Server (Deprecated)
#' @description Deprecated wrapper routing to [widget_timeline_server()].
#' @param id Shiny namespace ID.
#' @param urn Reactive or scalar school URN.
#' @export
server_school_timeline <- function(id, urn) {
  .Deprecated(
    new = "widget_timeline_server",
    package = "dauPortalTools",
    msg = "server_school_timeline() is deprecated; use widget_timeline_server() instead."
  )
  target_r <- shiny::reactive({
    u <- if (shiny::is.reactive(urn)) urn() else urn
    list(type = "School", id = u)
  })
  widget_timeline_server(id = id, target = target_r)
}
