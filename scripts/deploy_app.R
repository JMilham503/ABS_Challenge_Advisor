# ============================================================
# deploy_app.R: put the ABS Challenge Advisor online
# ============================================================
# Run this from RStudio with the repository root as the working
# directory (opening ABS-Challenge-Advisor.Rproj does this).
# Run it one step at a time (Ctrl+Enter on each block) the first time.

# ---- Step 1: make sure every package the app uses is installed ----
# shinyapps.io installs the same packages on its server, using the list
# rsconnect builds from my computer. So anything missing here would also
# be missing online. ggrepel (scatter labels) and ragg (the PNG download) are
# optional in the app, but installing them means the online app gets them too.
needed <- c("shiny", "bslib", "dplyr", "ggplot2", "gbm", "DT", "scales",
            "ggrepel", "ragg", "rsconnect")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing)

# ---- Step 2: test the app locally one more time ----
# shiny::runApp("shiny_app")

# ---- Step 3: (not needed) ----
# My app already lives on shinyapps.io (jmmilham.shinyapps.io/ABS_Challenge_Calc).
# RStudio remembers that account, so there is nothing to link. I do NOT run
# rsconnect::connectCloudUser() here: that is for Posit Connect Cloud, a
# different service, and it starts a brand new account signup.

# ---- Step 4: republish over the existing app ----
# The deployment record in shiny_app/rsconnect/shinyapps.io/jmmilham/ tells
# rsconnect which app this is. Naming the account, server, and app here makes
# sure it updates that app instead of asking where to publish.
# appFiles lists exactly what to upload, so stray files (like .Rhistory)
# stay on my computer. The whole bundle is about 5 MB.
# Run from the repository root (open the .Rproj first)
app_dir <- "shiny_app"   # relative to the repository root
stopifnot(file.exists(file.path(app_dir, "app.R")))   # stops here with a clear error if the path is wrong

rsconnect::deployApp(
  appDir      = app_dir,
  appName     = "ABS_Challenge_Calc",
  account     = "jmmilham",
  server      = "shinyapps.io",
  appFiles    = c("app.R", "app_data/app_data.rds", "app_data/abs_model.rds", "app_data/ump_model.rds"),
  forceUpdate = TRUE    # update without asking "are you sure?"
)

# When it finishes, the browser opens the live app. To update again later,
# save my changes and run Step 4 again.

# ---- Optional, later: moving to Posit Connect Cloud ----
# shinyapps.io is closing to new apps at the end of 2026. To move this app
# to Connect Cloud after the semester, run these two lines once instead:
# rsconnect::connectCloudUser()
# rsconnect::deployApp(appDir = "shiny_app", appTitle = "ABS Challenge Advisor")
