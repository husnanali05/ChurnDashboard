# ---- Loader defensif: aplikasi tidak akan exit status 1 ----
suppressPackageStartupMessages({
  base_pkgs <- c("shiny","shinydashboard","dplyr","ggplot2",
                 "caret","pROC","randomForest","e1071","DT","kernlab")
  missing <- setdiff(base_pkgs, rownames(installed.packages()))
  if (length(missing)) {
    ui <- fluidPage(
      h2("Startup error: missing packages on server"),
      tags$hr(),
      p("Paket inti berikut belum terpasang di shinyapps.io:"),
      tags$ul(lapply(missing, tags$li)),
      p("Pasang paket ini di project lokal lalu jalankan renv::snapshot(), kemudian deploy ulang.")
    )
    server <- function(...) {}
    shiny::shinyApp(ui, server); quit(save="no")
  }
  lapply(base_pkgs, require, character.only = TRUE)
})

# Nama skrip utama (pastikan sama persis)
MAIN_FILE <- "Syntax Final Project_Husnan Ali Husnain_5003211133.r"

# Cek file penting
need_files <- c("diabetes.csv", MAIN_FILE)
need_dirs  <- c("models")
problems <- character()
for (f in need_files) if (!file.exists(f)) problems <- c(problems, paste("File hilang:", f))
for (d in need_dirs)  if (!dir.exists(d))  problems <- c(problems, paste("Folder hilang:", d))

err <- NULL
if (!length(problems)) {
  tryCatch({
    # source skrip utama; harus mendefinisikan objek 'ui' dan 'server'
    source(MAIN_FILE, local = TRUE)
  }, error = function(e) err <<- e)
}

if (!is.null(err) || length(problems)) {
  ui <- fluidPage(
    tags$head(tags$style("pre{white-space:pre-wrap}")),
    h2("Application failed to initialize"),
    if (length(problems)) tagList(h4("Missing files/folders:"), tags$ul(lapply(problems, tags$li))),
    if (!is.null(err)) tagList(h4("Error while sourcing main script:"), pre(conditionMessage(err))),
    h4("Working directory contents:"), pre(paste(list.files(".", all.files=TRUE), collapse="\n")),
    if (dir.exists("models")) tagList(h4("models/ contents:"), pre(paste(list.files("models", all.files=TRUE), collapse="\n")))
  )
  server <- function(...) {}
  shiny::shinyApp(ui, server); quit(save="no")
}

# Jika sukses: jalankan app normal
shiny::shinyApp(ui = ui, server = server)