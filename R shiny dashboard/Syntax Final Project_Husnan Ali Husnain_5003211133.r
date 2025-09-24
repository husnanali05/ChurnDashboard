# ===== Hilangkan warning global binding =====
utils::globalVariables(c(
  "Feature","Importance","Probability","Class","BMI","Age",
  "BMI_Category","Count","Proportion","Age_Category","kable"
))

# ===== Helper: load paket opsional =====
optlib <- function(pkg) if (requireNamespace(pkg, quietly = TRUE)) library(pkg, character.only = TRUE)

# ===== Libraries (wajib) =====
library(kernlab)   # backend SVM untuk caret::svmRadial ketika predict
library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(caret)
library(pROC)
library(randomForest)
library(e1071)
library(tidyr)
library(openxlsx)
library(DT)
library(rlang)

# ===== Libraries (opsional) =====
optlib("readxl")
optlib("plotly")
optlib("sf")
optlib("shinydashboardPlus")
optlib("dashboardthemes")
optlib("xgboost")
optlib("ggcorrplot")
optlib("gridExtra")   # untuk render tabel ke PDF (opsional)
optlib("grid")        # dipakai saat render tableGrob

# ===== Data =====
stopifnot(file.exists("diabetes.csv"))
data <- read.csv("diabetes.csv")
data$Outcome <- factor(data$Outcome, labels = c("Healthy","Diabetes"))
data <- na.omit(data)

data_vis <- data %>%
  mutate(
    BMI_Category = case_when(
      BMI < 18.5 ~ "Underweight",
      BMI >= 18.5 & BMI < 24.9 ~ "Normal",
      BMI >= 25   & BMI < 29.9 ~ "Overweight",
      BMI >= 30   & BMI < 34.9 ~ "Obesity Class I",
      BMI >= 35   & BMI < 39.9 ~ "Obesity Class II",
      BMI >= 40              ~ "Obesity Class III"
    ),
    Age_Category = case_when(
      Age < 30 ~ "Under 30",
      Age >= 30 & Age < 40 ~ "30-39",
      Age >= 40 & Age < 50 ~ "40-49",
      Age >= 50 & Age < 60 ~ "50-59",
      Age >= 60           ~ "60 and above"
    )
  )

# ===== UI =====
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = tagList(icon("heartbeat"), " Diabetes Data"),
    tags$li(
      class = "dropdown", style = "position: relative;",
      tags$img(
        src   = "https://raw.githubusercontent.com/husnanali05/FP_Datmin/main/foto%20pp.jpg",
        style = "width: 40px; height: 40px; border-radius: 50%; cursor: pointer; margin: 10px;",
        id    = "profile-icon"
      ),
      tags$div(
        id = "popup-menu", class = "dropdown-content",
        style = "display:none; position:absolute; right:0; top:50px;
                 background-color:#333; color:white; border-radius:5px; padding:10px; z-index:999;",
        tags$a(href="mailto:husnanalih@gmail.com",
               style="color:white; text-decoration:none; display:flex; align-items:center; margin-bottom:10px;",
               tags$i(class="fa fa-envelope", style="margin-right:10px;"), "Email"),
        tags$a(href="tel:+6285159560400",
               style="color:white; text-decoration:none; display:flex; align-items:center;",
               tags$i(class="fa fa-phone", style="margin-right:10px;"), "Telepon")
      )
    )
  ),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Beranda",       tabName="beranda",       icon=icon("house")),
      menuItem("Creator",       tabName="about",         icon=icon("user")),
      menuItem("Database",      tabName="database",      icon=icon("database")),
      menuItem("Visualization", tabName="visualization", icon=icon("chart-bar")),
      menuItem("Classification",tabName="classification",icon=icon("project-diagram")),
      menuItem("Prediction",    tabName="prediction",    icon=icon("calculator"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .dropdown-content { box-shadow:0 8px 16px rgba(0,0,0,.2); }
        .dropdown-content a:hover { background:#575757; }
        .bg-image {
          background-image:url('https://raw.githubusercontent.com/husnanali05/FP_Datmin/main/Blue%20Lines%20World%20Diabetes%20Day%20Social%20Media%20Graphic.png');
          background-size:cover; height:100vh; color:white; display:flex; align-items:center; justify-content:center; text-align:center;
        }
        .custom-text { font-family:Arial, sans-serif; font-size:64px; font-weight:bold; text-shadow:3px 3px 6px rgba(0,0,0,.7); }
        .profile-container { display:flex; flex-direction:column; align-items:center; text-align:center; }
        .circle-image { border-radius:50%; width:200px; height:200px; object-fit:cover; margin-top:20px; box-shadow:0 4px 8px rgba(0,0,0,.7); }
        .created-by { font-size:24px; margin-top:10px; font-weight:bold; text-shadow:2px 2px 4px rgba(0,0,0,.7); }
        .name-text  { font-size:32px; margin-top:10px; font-weight:bold; text-shadow:2px 2px 4px rgba(0,0,0,.7); }
        .nrp-text   { font-size:24px; margin-top:5px;  font-weight:bold; color:#FFD700; text-shadow:2px 2px 4px rgba(0,0,0,.7); }
      ")),
      tags$script(HTML("
        $(document).ready(function(){
          $('#profile-icon').on('click', function(){ $('#popup-menu').toggle(); });
          $(document).on('click', function(e){
            if (!$(e.target).closest('#profile-icon, #popup-menu').length) $('#popup-menu').hide();
          });
        });
      "))
    ),
    tabItems(
      # --- Beranda ---
      tabItem("beranda", div(class="bg-image", div(class="custom-text", h1("Pima Indians Diabetes Analysis")))),

      # --- Creator ---
      tabItem("about",
        div(class="bg-image",
            div(class="profile-container",
                h3(class="created-by","Created by"),
                img(src="https://raw.githubusercontent.com/husnanali05/FP_Datmin/main/foto%20ali.jpg", class="circle-image"),
                h3(class="name-text","Husnan Ali Husnain"),
                h4(class="nrp-text","Institute Technology Sepuluh Nopember")
            )
        )
      ),

      # --- Visualization ---
      tabItem("visualization",
        fluidRow(
          valueBoxOutput("total_diabetes", width=4),
          valueBoxOutput("average_age",   width=4),
          valueBoxOutput("average_bmi",   width=4)
        ),
        fluidRow(
          box(title="Select Diabetes Status", status="info", solidHeader=TRUE, width=12,
              selectInput("diabetes_status","Choose Status:", choices=c("All","Healthy","Diabetes"), selected="All"))
        ),
        fluidRow(
          column(6, box(title="Distribution of BMI by Diabetes Status", status="primary", solidHeader=TRUE, width=12,
                        plotOutput("bmi_plot", height="360px"))),
          column(6, box(title="BMI vs Age by Diabetes", status="primary", solidHeader=TRUE, width=12,
                        plotOutput("bmi_age_plot", height="360px")))
        ),
        fluidRow(
          column(6, box(title="Distribution of Diabetes by BMI Category", status="primary", solidHeader=TRUE, width=12,
                        plotOutput("diabetes_distribution_plot", height="360px"))),
          column(6, box(title="Age Category Distribution by Diabetes Status", status="primary", solidHeader=TRUE, width=12,
                        plotOutput("age_distribution_plot", height="360px")))
        ),
        fluidRow(
          column(12, box(title="Diabetes Status Distribution", status="primary", solidHeader=TRUE, width=12,
                         plotOutput("diabetes_status_plot", height="360px")))
        )
      ),

      # --- Classification (memuat artefak pre-trained) ---
      tabItem("classification",
        fluidRow(
          box(title="Model Training and Evaluation", status="primary", solidHeader=TRUE, width=12,
              actionButton("train_model","Train Models"),
              tableOutput("model_results"),
              plotOutput("roc_curve", height="360px")),
          box(title="Feature Importance", status="primary", solidHeader=TRUE, width=12,
              plotOutput("feature_importance_plot", height="360px"))
        )
      ),

      # --- Prediction ---
      tabItem("prediction",
        fluidRow(
          box(title="Input Features", status="warning", solidHeader=TRUE, width=4,
              numericInput("Pregnancies","Pregnancies:", value=0,  min=0),
              numericInput("Glucose","Glucose:", value=120, min=0),
              numericInput("BloodPressure","Blood Pressure:", value=70, min=0),
              numericInput("SkinThickness","Skin Thickness:", value=20, min=0),
              numericInput("Insulin","Insulin:", value=80, min=0),
              numericInput("BMI","BMI:", value=25, min=0),
              numericInput("DiabetesPedigreeFunction","Diabetes Pedigree Function:", value=0.5, min=0),
              numericInput("Age","Age:", value=30, min=0),
              selectInput("model_select","Select Model:",
                          choices=c("Random Forest","SVM","Logistic Regression"),
                          selected="Random Forest"),
              actionButton("predict","Predict")
          ),
          box(title="Prediction Result", status="primary", solidHeader=TRUE, width=8,
              verbatimTextOutput("prediction_result"),
              verbatimTextOutput("model_performance"),
              plotOutput("prediction_pie_chart", height="320px"))
        )
      ),

      # --- Database ---
      tabItem("database",
        fluidRow(
          box(title="Database", status="primary", solidHeader=TRUE, width=12,
              actionButton("about_data_btn", label=tagList(icon("info-circle"), " About Data"), class="btn-info"),
              actionButton("show_table",   "Data Table",   icon=icon("table")),
              actionButton("show_summary", "Data Summary", icon=icon("clipboard-list")),
              downloadButton("download_csv",   "Download CSV"),
              downloadButton("download_pdf",   "Download PDF"),
              downloadButton("download_excel", "Download Excel"),
              uiOutput("dynamic_content"))
        )
      )
    )
  )
)

# ===== Server =====
server <- function(input, output, session) {

  # --- Summary sederhana untuk tab Database ---
  output$data_summary <- renderTable({ as.data.frame(summary(data)) })

  # --- Placeholder histogram (biarkan seperti aslinya) ---
  output$histogram_plot <- renderPlot({
    ggplot(data, aes(x = !!sym(input$plot_var))) +
      geom_histogram(bins = input$bins, fill="blue", color="black") +
      theme_minimal() +
      labs(title=paste("Histogram of", input$plot_var), x=input$plot_var, y="Frequency")
  })

  # --- Reactive container untuk model ---
  models <- reactiveValues(rf=NULL, svm=NULL, log=NULL, preProc=NULL)

  # --- Load artefak pre-trained (.rds) TANPA training ---
  observeEvent(input$train_model, {
    files <- c("models/rf_model.rds","models/svm_model.rds","models/log_model.rds",
               "models/results.rds","models/fi.rds","models/rocs.rds","models/preprocess.rds")
    missing <- files[!file.exists(files)]
    if (length(missing)) {
      showNotification(paste("Model files missing:", paste(missing, collapse=", ")),
                       type="error", duration=10)
      return(NULL)
    }

    tryCatch({
      models$rf      <- readRDS("models/rf_model.rds")
      models$svm     <- readRDS("models/svm_model.rds")
      models$log     <- readRDS("models/log_model.rds")
      models$preProc <- readRDS("models/preprocess.rds")
      res            <- readRDS("models/results.rds")
      fi             <- readRDS("models/fi.rds")
      rocs           <- readRDS("models/rocs.rds")

      output$model_results <- renderTable(res)

      output$feature_importance_plot <- renderPlot({
        importance_data <- as.data.frame(fi$importance)
        importance_data$Feature <- rownames(importance_data)
        colnames(importance_data) <- c("Importance","Feature")
        ggplot(importance_data, aes(x=reorder(Feature, Importance), y=Importance)) +
          geom_bar(stat="identity", fill="lightblue") +
          labs(title="Feature Importance", x="Features", y="Importance") +
          coord_flip() + theme_minimal()
      }, res = 96)

      output$roc_curve <- renderPlot({
        plot(rocs$rf,  col="red",   main="ROC Curves")
        lines(rocs$svm, col="blue")
        lines(rocs$log, col="green")
        legend("bottomright", legend=c("Random Forest","SVM","Logistic Regression"),
               col=c("red","blue","green"), lwd=2)
      }, res = 96)

      showNotification("✅ Pre-trained models loaded.", type="message", duration=4)
    }, error=function(e){
      showNotification(paste("Failed to load models:", conditionMessage(e)),
                       type="error", duration=10)
    })
  })

  # --- Prediction: anti-crash + fallback ---
  observeEvent(input$predict, {
    selected_model <- switch(input$model_select,
      "Random Forest"       = models$rf,
      "SVM"                 = models$svm,
      "Logistic Regression" = models$log
    )
    validate(need(!is.null(selected_model),
                  "Model belum dimuat. Klik 'Train Models' (hanya memuat file .rds)."))

    newx <- data.frame(
      Pregnancies = input$Pregnancies,
      Glucose     = input$Glucose,
      BloodPressure = input$BloodPressure,
      SkinThickness = input$SkinThickness,
      Insulin     = input$Insulin,
      BMI         = input$BMI,
      DiabetesPedigreeFunction = input$DiabetesPedigreeFunction,
      Age         = input$Age
    )
    # Terapkan preProcess jika tersedia
    if (!is.null(models$preProc)) {
      newx <- tryCatch(predict(models$preProc, newx), error=function(e) newx)
    }

    pred <- try(predict(selected_model, newx), silent=TRUE)
    if (inherits(pred, "try-error")) {
      msg <- paste("Gagal predict class:", conditionMessage(attr(pred,"condition")))
      showNotification(msg, type="error", duration=8)
      output$prediction_result    <- renderText(msg)
      output$model_performance    <- renderText("")
      output$prediction_pie_chart <- renderPlot(NULL)
      return(invisible(NULL))
    }

    pp <- try(predict(selected_model, newx, type="prob"), silent=TRUE)
    if (inherits(pp, "try-error") || !all(c("Healthy","Diabetes") %in% colnames(pp))) {
      pp <- data.frame(Healthy = NA_real_, Diabetes = NA_real_)
    }

    pred_class <- ifelse(as.character(pred) == "Diabetes","Diabetes","Healthy")

    output$prediction_result <- renderText({
      pr <- round(pp[,"Diabetes"], 3)
      concl <- ifelse(!is.na(pr) && pr > 0.5,
        "Kesimpulan: Individu ini diprediksi berisiko tinggi diabetes. Konsultasi ke tenaga kesehatan disarankan.",
        "Kesimpulan: Individu ini diprediksi tidak diabetes. Tetap jaga pola hidup sehat.")
      paste0("Prediction: ", pred_class,
             "\nProbability of Diabetes: ", ifelse(is.na(pp[,"Diabetes"]), "N/A", pr),
             "\n\n", concl)
    })

    if (!is.null(selected_model$results) && "ROC" %in% names(selected_model$results)) {
      best <- selected_model$results[which.max(selected_model$results$ROC), , drop=FALSE]
      output$model_performance <- renderText({
        paste(
          "Model Performance for", input$model_select, ":",
          "\nAccuracy:",    ifelse("Accuracy" %in% names(best), round(best$Accuracy, 3), "N/A"),
          "\nSensitivity:", ifelse("Sens"     %in% names(best), round(best$Sens, 3), "N/A"),
          "\nSpecificity:", ifelse("Spec"     %in% names(best), round(best$Spec, 3), "N/A"),
          "\nAUC:",         round(best$ROC, 3)
        )
      })
    } else {
      output$model_performance <- renderText("Ringkasan performa tidak tersedia untuk model ini.")
    }

    output$prediction_pie_chart <- renderPlot({
      pie_data <- data.frame(
        Class = c("Healthy","Diabetes"),
        Probability = c(pp[,"Healthy"], pp[,"Diabetes"])
      )
      ggplot(pie_data, aes(x="", y=Probability, fill=Class)) +
        geom_bar(stat="identity", width=1, na.rm=TRUE) +
        coord_polar(theta="y") + theme_void() +
        labs(title="Prediction Probability Distribution") +
        scale_fill_manual(values=c("Healthy"="lightblue", "Diabetes"="pink"))
    }, res = 96)
  })

  # --- Toggle table/summary di tab Database ---
  show_content <- reactiveVal("table")
  observeEvent(input$show_table,   { show_content("table") })
  observeEvent(input$show_summary, { show_content("summary") })

  output$data_table <- DT::renderDataTable({
    DT::datatable(data, options=list(pageLength=10, lengthMenu=c(5,10,25,50), autoWidth=TRUE, scrollX=TRUE))
  })
  output$dynamic_content <- renderUI({
    if (show_content() == "table") dataTableOutput("data_table") else tableOutput("data_summary")
  })

  # --- Downloads ---
  output$download_csv <- downloadHandler(
    filename = function() paste0("data_summary_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(data, file, row.names = FALSE)
  )
  output$download_pdf <- downloadHandler(
    filename = function() paste0("data_summary_", Sys.Date(), ".pdf"),
    content  = function(file) {
      sum_df <- as.data.frame(summary(data))
      pdf(file)
      if (requireNamespace("gridExtra", quietly = TRUE) && requireNamespace("grid", quietly = TRUE)) {
        grid::grid.newpage(); grid::grid.draw(gridExtra::tableGrob(sum_df))
      } else { plot.new(); text(0.5,0.5,"gridExtra/grid tidak tersedia di server") }
      dev.off()
    }
  )
  output$download_excel <- downloadHandler(
    filename = function() paste0("data_summary_", Sys.Date(), ".xlsx"),
    content  = function(file) openxlsx::write.xlsx(data, file)
  )

  # --- Visualization plots (rapi & legend di bawah) ---
  output$bmi_plot <- renderPlot({
    ggplot(filtered_data(), aes(x=BMI, fill=Outcome)) +
      geom_histogram(position="identity", bins=30, alpha=0.6, color="black") +
      labs(x="BMI", y="Count") +
      scale_fill_manual(values=c("lightblue","lightcoral"), labels=c("Healthy","Diabetes")) +
      theme_minimal() + theme(legend.title=element_blank(), legend.position="bottom")
  }, res = 96)

  output$bmi_age_plot <- renderPlot({
    ggplot(filtered_data(), aes(x=BMI, y=Age, color=Outcome)) +
      geom_point(size=3, alpha=0.6) +
      scale_color_manual(values=c("lightblue","darkblue"), labels=c("Healthy","Diabetes")) +
      labs(x="BMI", y="Age") +
      theme_minimal() + theme(legend.title=element_blank(), legend.position="bottom")
  }, res = 96)

  output$diabetes_distribution_plot <- renderPlot({
    bmi_dist <- filtered_data() %>%
      filter(!is.na(BMI_Category) & !is.na(Outcome)) %>%
      group_by(BMI_Category, Outcome) %>%
      summarise(Count = n(), .groups="drop_last") %>%
      mutate(Proportion = Count / sum(Count)) %>%
      ungroup()
    ggplot(bmi_dist, aes(x=BMI_Category, y=Proportion, fill=Outcome)) +
      geom_bar(stat="identity", position="fill", width=0.7) +
      coord_flip() +
      scale_fill_manual(values=c("darkblue","orange"), labels=c("No Diabetes","Diabetes")) +
      labs(x="BMI Category", y="Proportion") +
      theme_minimal() + theme(legend.title=element_blank(), legend.position="bottom")
  }, res = 96)

  output$age_distribution_plot <- renderPlot({
    age_dist <- filtered_data() %>%
      filter(!is.na(Age_Category) & !is.na(Outcome)) %>%
      group_by(Age_Category, Outcome) %>% summarise(Count = n(), .groups="drop")
    ggplot(age_dist, aes(x=Age_Category, y=Count, fill=Outcome)) +
      geom_bar(stat="identity", position="dodge") +
      scale_fill_manual(values=c("lightblue","lightcoral"), labels=c("Healthy","Diabetes")) +
      labs(x="Age Category", y="Count") +
      theme_minimal() + theme(legend.title=element_blank(), legend.position="bottom")
  }, res = 96)

  output$diabetes_status_plot <- renderPlot({
    diabetes_dist <- filtered_data() %>% group_by(Outcome) %>% summarise(Count=n(), .groups="drop")
    ggplot(diabetes_dist, aes(x="", y=Count, fill=Outcome)) +
      geom_bar(stat="identity", width=1) +
      coord_polar("y", start=0) +
      scale_fill_manual(values=c("lightblue","lightcoral")) +
      labs(x="", y="") +
      theme_void() + theme(legend.title=element_blank(), legend.position="bottom")
  }, res = 96)

  # --- Value boxes ---
  total_diabetes <- sum(data$Outcome == "Diabetes")
  average_age <- mean(data$Age)
  average_bmi <- mean(data$BMI[data$Outcome == "Diabetes"], na.rm=TRUE)

  output$total_diabetes <- renderValueBox({
    valueBox(format(total_diabetes, big.mark=","), "Total Diabetes Cases",
             icon=icon("heartbeat"), color="red")
  })
  output$average_age <- renderValueBox({
    valueBox(round(average_age, 2), "Average Age of Diabetes Patients",
             icon=icon("user-md"), color="orange")
  })
  output$average_bmi <- renderValueBox({
    valueBox(round(average_bmi, 2), "Average BMI of Diabetes Patients",
             icon=icon("weight"), color="green")
  })

  # --- Modal About Data ---
  observeEvent(input$about_data_btn, {
    showModal(modalDialog(
      title="About Data", easyClose=TRUE, footer=NULL,
      p("This dataset includes various health metrics related to diabetes, including data on pregnancies, glucose levels, blood pressure, skin thickness, insulin levels, BMI, and more."),
      p("For more information on diabetes, please refer to the following article:"),
      tags$a(href="https://www.who.int/health-topics/diabetes?gad_source=1&gclid=CjwKCAiA9vS6BhA9EiwAJpnXw8c84caahJQg2dcnrVLN_msMpq16ei6Flx25j8XlJxbMjActW3q5MhoCEo8QAvD_BwE#tab=tab_1",
             "WHO - Diabetes"),
      p("Diabetes is a chronic, metabolic disease characterized by elevated levels of blood glucose, leading to severe complications if not managed properly."),
      p("This dataset aims to aid in understanding the factors associated with diabetes and improving health outcomes.")
    ))
  })

  # --- Helper untuk visualisasi (filter) ---
  filtered_data <- reactive({
    if (input$diabetes_status == "All") data_vis
    else dplyr::filter(data_vis, Outcome == input$diabetes_status)
  })
}

# ⚠️ Jangan panggil shinyApp di file ini (dipanggil dari app.R)
# shinyApp(ui = ui, server = server)