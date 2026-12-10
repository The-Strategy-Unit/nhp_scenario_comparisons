deploy <- function(type = c("dev", "prod")) {
  type <- match.arg(type)

  # prod details
  app_id <- "3f637c36-ce17-4074-b025-508adcb416ee"
  app_name <- "scenario-comparison-app"
  app_title <- "Compare OpenPlan hospital demand model scenarios"

  if (type == "dev") {
    app_id <- "65075613-082e-4c53-acc1-b5e6a1c2a092"
    app_name <- paste0(app_name, "-dev")
    app_title <- paste(app_title, "(dev)")
  }

  rsconnect::deployApp(
    appName = app_name,
    appTitle = app_title,
    server = "connect.strategyunitwm.nhs.uk",
    appId = app_id,
    appFiles = c(
      "app.R",
      "R/",
      "inst/app",
      "DESCRIPTION"
    ),
    envVars = c(
      "AZ_STORAGE_EP",
      "AZ_TABLE_EP",
      "AZ_TABLE_NAME",
      "AZ_STORAGE_CONTAINER_RESULTS",
      "FEEDBACK_FORM_URL"
    ),
    lint = FALSE,
    forceUpdate = TRUE
  )
}

# Deploy development version between releases to
# https://connect.strategyunitwm.nhs.uk/nhp/dev/scenario_comparison/
deploy(type = "dev")

# Deploy on release to
# https://connect.strategyunitwm.nhs.uk/nhp/scenario_comparison/
deploy(type = "prod")
