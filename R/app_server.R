#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {

  ctx <- app_context()

  # Active UI language; all translatable UI renders from this
  lang_r <- phrshiny::phr_lang_server(input, session)

  volumes <- c(Home = fs::path_home())

  output$app_menu <- renderUI(app_menu_ui(lang_r()))
  output$app_title <- renderText(phrutils::phr_txt(ctx$title, lang = lang_r()))

  # ---- Initialize session state ----
  phrshiny::phr_echo_notifications(prod = golem::app_prod())
  phrshiny::phr_check_api(ctx$api_requirements, ctx$api_init_checks, ctx$app_label)

  phrshiny::phr_configure_session(
    app_package = ctx$app_package,
    settings = ctx$settings(),
    livelihoods = ctx$livelihoods,
    alias_module = "protocol"
  )

  mei_session <- phrshiny::phr_startup_guard(app_label = ctx$app_label, expr =
    phrshiny::phr_init_session(session, project_name = ctx$project_name),
    stage = "init_session", session = session
  )

  phrshiny::phr_startup_guard(app_label = ctx$app_label, expr =
    phrshiny::phr_set_module(module_name = "protocol",
                             module_object = ctx$new_protocol(),
                             session = session),
    stage = "new_protocol / set_module", session = session
  )

  phrshiny::phr_workflow_server(input, output, session, app_workflow(), mei_session, lang_r)

  # ---- Modules ----
  data_config <- app_data_config()
  phrshiny::mod_phr_goals_server("goals", config = app_goals_config())
  phrshiny::mod_phr_data_import_server("data_import", data_config, lang_r)

  # ---- Project save/load and shell (About, logs) ----
  save_project <- phrshiny::phr_project_files_server(
    input, session,
    file_ext = ctx$file_ext, file_version = ctx$file_version, volumes = volumes
  )
  phrshiny::phr_shell_server(
    input, session,
    save_project = save_project,
    log_prefix = ctx$log_prefix,
    about_title = ctx$about_title,
    about = ctx$about,
    lang_r = lang_r
  )
}
