# ============================================================================
# StreetCode Student Success Prediction App
# ============================================================================
# A fully local R Shiny app that trains a predictive model on survey data
# to predict student success and provides actionable recommendations.

library(shiny)
library(bslib)
library(tidyverse)
library(tidymodels)
library(janitor)
library(broom)
library(yardstick)
library(glmnet)
library(scales)

# ============================================================================
# Helper Functions
# ============================================================================

# Load and prepare data
load_data <- function(file_path = "data/surveys.csv") {
  if (!file.exists(file_path)) {
    stop("surveys.csv not found in data/ folder. Please place the file there and restart the app.")
  }
  
  df <- read_csv(file_path, show_col_types = FALSE) %>%
    clean_names()
  
  # Check required columns
  required_cols <- c("survey_first_excite", "survey_first_teach", 
                     "survey_first_likeme", "survey_first_belong", 
                     "survey_last_teach")
  
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    stop(paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
  }
  
  # Coerce to numeric and clamp predictors to [1,10]
  df <- df %>%
    mutate(across(c(survey_first_excite, survey_first_teach, 
                    survey_first_likeme, survey_first_belong), 
                  ~ pmin(10, pmax(1, as.numeric(.)))),
           survey_last_teach = as.numeric(survey_last_teach))
  
  return(df)
}

# Create success variable based on threshold
create_success_variable <- function(df, threshold = 8.0) {
  df %>%
    filter(!is.na(survey_last_teach)) %>%
    mutate(success = factor(if_else(survey_last_teach >= threshold, 1, 0),
                            levels = c(0, 1)))
}

# Train model
train_model <- function(df, model_type = "logistic", seed = 123) {
  set.seed(seed)
  
  # Check if we have enough data
  if (nrow(df) < 20) {
    stop("Insufficient data for training. Need at least 20 complete rows.")
  }
  
  # Split data
  split <- initial_split(df, prop = 0.75, strata = success)
  train_data <- training(split)
  test_data <- testing(split)
  
  # Create recipe
  rec <- recipe(success ~ survey_first_excite + survey_first_teach + 
                  survey_first_likeme + survey_first_belong, 
                data = train_data) %>%
    step_impute_median(all_predictors()) %>%
    step_normalize(all_predictors())
  
  # Model specification
  if (model_type == "logistic") {
    mod_spec <- logistic_reg() %>%
      set_engine("glm") %>%
      set_mode("classification")
    
    # Workflow
    wf <- workflow() %>%
      add_recipe(rec) %>%
      add_model(mod_spec)
    
    # Fit
    final_fit <- fit(wf, data = train_data)
    
  } else {  # regularized logistic
    mod_spec <- logistic_reg(penalty = tune(), mixture = 1) %>%
      set_engine("glmnet") %>%
      set_mode("classification")
    
    wf <- workflow() %>%
      add_recipe(rec) %>%
      add_model(mod_spec)
    
    # Cross-validation
    folds <- vfold_cv(train_data, v = 5, strata = success)
    
    # Grid search
    lambda_grid <- grid_regular(penalty(range = c(-3, 0)), levels = 20)
    
    tune_results <- tune_grid(
      wf,
      resamples = folds,
      grid = lambda_grid,
      metrics = metric_set(roc_auc, accuracy)
    )
    
    # Select best
    best_params <- select_best(tune_results, metric = "roc_auc")
    
    final_fit <- finalize_workflow(wf, best_params) %>%
      fit(data = train_data)
  }
  
  # Predictions on test set
  test_pred <- augment(final_fit, test_data)
  
  # Metrics
  metrics <- test_pred %>%
    metrics(truth = success, estimate = .pred_class, .pred_1)
  
  conf_mat <- test_pred %>%
    conf_mat(truth = success, estimate = .pred_class)
  
  return(list(
    workflow = final_fit,
    train_data = train_data,
    test_data = test_data,
    test_pred = test_pred,
    metrics = metrics,
    conf_mat = conf_mat,
    recipe = rec
  ))
}

# Get coefficients with odds ratios
get_coefficients <- function(model_obj) {
  tryCatch({
    fitted_model <- extract_fit_parsnip(model_obj$workflow)
    
    if (inherits(fitted_model$fit, "glm")) {
      coef_tbl <- tidy(fitted_model, conf.int = TRUE, exponentiate = FALSE) %>%
        mutate(
          odds_ratio = exp(estimate),
          or_lower = exp(conf.low),
          or_upper = exp(conf.high)
        ) %>%
        select(term, estimate, std.error, statistic, p.value, 
               odds_ratio, or_lower, or_upper)
      return(coef_tbl)
    } else {
      NULL
    }
  }, error = function(e) NULL)
}

# Get variable importance for glmnet
get_variable_importance <- function(model_obj) {
  tryCatch({
    fitted_model <- extract_fit_parsnip(model_obj$workflow)
    
    if (inherits(fitted_model$fit, "glmnet")) {
      coefs <- coef(fitted_model$fit, s = fitted_model$fit$lambda.min)
      coef_df <- as.matrix(coefs) %>%
        as.data.frame() %>%
        rownames_to_column("term") %>%
        rename(coefficient = s1) %>%
        filter(term != "(Intercept)") %>%
        mutate(importance = abs(coefficient)) %>%
        arrange(desc(importance))
      return(coef_df)
    } else {
      # For standard logistic, use absolute standardized coefficients
      coef_tbl <- get_coefficients(model_obj)
      if (!is.null(coef_tbl)) {
        coef_tbl %>%
          filter(term != "(Intercept)") %>%
          mutate(importance = abs(estimate)) %>%
          select(term, estimate, importance) %>%
          arrange(desc(importance))
      } else {
        NULL
      }
    }
  }, error = function(e) NULL)
}

# Make prediction with recommendation
predict_success <- function(model_obj, input_data) {
  pred <- predict(model_obj$workflow, input_data, type = "prob")
  prob <- pred$.pred_1
  
  # Recommendation buckets
  if (prob < 0.40) {
    recommendation <- "Likely needs additional support"
    color <- "danger"
  } else if (prob < 0.60) {
    recommendation <- "Borderline: monitor progress"
    color <- "warning"
  } else {
    recommendation <- "Likely does not need additional support"
    color <- "success"
  }
  
  # Get main driver
  importance <- get_variable_importance(model_obj)
  if (!is.null(importance) && nrow(importance) > 0) {
    main_driver <- importance$term[1] %>%
      str_remove("survey_first_") %>%
      str_to_title()
  } else {
    main_driver <- "survey responses"
  }
  
  rationale <- paste0("Based on the model, ", main_driver, 
                     " appears to be the main driver of this prediction.")
  
  return(list(
    probability = prob,
    recommendation = recommendation,
    color = color,
    rationale = rationale
  ))
}

# ============================================================================
# UI
# ============================================================================

ui <- page_navbar(
  title = "StreetCode Student Success Predictor",
  theme = bs_theme(
    bootswatch = "flatly",
    primary = "#2C3E50",
    base_font = font_google("Roboto")
  ),
  
  # Main Prediction Tab
  nav_panel(
    title = "Predict Success",
    icon = icon("chart-line"),
    layout_sidebar(
      sidebar = sidebar(
        title = "Model Configuration",
        width = 300,
        
        selectInput("model_type", 
                    "Model Type",
                    choices = c("Logistic Regression" = "logistic",
                              "Regularized Logistic (glmnet)" = "glmnet"),
                    selected = "logistic"),
        
        sliderInput("threshold",
                    "Success Threshold (survey_last_teach)",
                    min = 1, max = 10, value = 8.0, step = 0.1),
        
        hr(),
        
        h5("Student Survey Responses (1-10)"),
        helpText("Enter first survey responses:"),
        
        sliderInput("excite",
                    "Excitement Level",
                    min = 1, max = 10, value = 7, step = 1),
        
        sliderInput("teach",
                    "Teaching Quality",
                    min = 1, max = 10, value = 8, step = 1),
        
        sliderInput("likeme",
                    "Instructor Like Me",
                    min = 1, max = 10, value = 7, step = 1),
        
        sliderInput("belong",
                    "Sense of Belonging",
                    min = 1, max = 10, value = 7, step = 1),
        
        hr(),
        
        actionButton("predict_btn", "Predict Success", 
                    class = "btn-primary btn-lg w-100",
                    icon = icon("calculator"))
      ),
      
      # Main panel
      card(
        card_header("Prediction Results"),
        card_body(
          uiOutput("prediction_output"),
          hr(),
          h5("Input Summary"),
          tableOutput("input_table")
        )
      )
    )
  ),
  
  # Diagnostics Tab
  nav_panel(
    title = "Model Diagnostics",
    icon = icon("stethoscope"),
    
    layout_columns(
      col_widths = c(6, 6),
      
      card(
        card_header("Test Set Performance"),
        card_body(
          tableOutput("metrics_table")
        )
      ),
      
      card(
        card_header("Confusion Matrix"),
        card_body(
          plotOutput("confusion_plot", height = "300px")
        )
      ),
      
      card(
        card_header("Model Coefficients / Variable Importance"),
        card_body(
          uiOutput("coef_or_importance")
        )
      ),
      
      card(
        card_header("Variable Importance Plot"),
        card_body(
          plotOutput("importance_plot", height = "300px")
        )
      )
    )
  ),
  
  # About Tab
  nav_panel(
    title = "About",
    icon = icon("info-circle"),
    
    card(
      card_header("About This App"),
      card_body(
        h4("StreetCode Student Success Prediction"),
        p("This app predicts student success based on initial survey responses from four key dimensions:"),
        tags$ul(
          tags$li("Excitement level about the course"),
          tags$li("Perceived teaching quality"),
          tags$li("Feeling that instructor is like them"),
          tags$li("Sense of belonging in the program")
        ),
        p("Success is defined as scoring at or above a configurable threshold on the final survey's 'teaching quality' question."),
        hr(),
        h5("How to Use:"),
        tags$ol(
          tags$li("Ensure surveys.csv is placed in the data/ folder"),
          tags$li("Select a model type (standard or regularized logistic regression)"),
          tags$li("Adjust the success threshold if needed (default: 8.0)"),
          tags$li("Enter student survey responses using the sliders"),
          tags$li("Click 'Predict Success' to see the predicted probability and recommendation"),
          tags$li("View diagnostics to understand model performance")
        ),
        hr(),
        h5("Data Privacy:"),
        p("All data processing happens locally on your machine. No data is uploaded to any external service."),
        p(class = "text-muted", "Built with R Shiny, tidymodels, and bslib")
      )
    )
  )
)

# ============================================================================
# Server
# ============================================================================

server <- function(input, output, session) {
  
  # Load data once at startup with error handling
  raw_data <- reactive({
    tryCatch({
      load_data("data/surveys.csv")
    }, error = function(e) {
      showNotification(
        paste("Error loading data:", e$message),
        type = "error",
        duration = NULL
      )
      NULL
    })
  })
  
  # Train model (reactive to threshold and model type changes)
  model_obj <- reactiveVal(NULL)
  
  observeEvent(c(input$threshold, input$model_type, raw_data()), {
    req(raw_data())
    
    # Create processed data with current threshold
    processed <- tryCatch({
      create_success_variable(raw_data(), input$threshold)
    }, error = function(e) {
      showNotification(
        paste("Error processing data:", e$message),
        type = "error",
        duration = 5
      )
      return(NULL)
    })
    
    req(processed)
    
    withProgress(message = "Training model...", value = 0, {
      tryCatch({
        incProgress(0.3, detail = "Preparing data...")
        model <- train_model(processed, model_type = input$model_type)
        incProgress(0.7, detail = "Finalizing...")
        model_obj(model)
        showNotification("Model trained successfully!", type = "message", duration = 2)
      }, error = function(e) {
        showNotification(
          paste("Error training model:", e$message),
          type = "error",
          duration = NULL
        )
        model_obj(NULL)
      })
    })
  }, ignoreNULL = TRUE, ignoreInit = FALSE)
  
  # Prediction results
  prediction_result <- eventReactive(input$predict_btn, {
    req(model_obj())
    
    input_df <- tibble(
      survey_first_excite = input$excite,
      survey_first_teach = input$teach,
      survey_first_likeme = input$likeme,
      survey_first_belong = input$belong
    )
    
    predict_success(model_obj(), input_df)
  })
  
  # Render prediction output
  output$prediction_output <- renderUI({
    req(prediction_result())
    
    result <- prediction_result()
    
    div(
      class = "text-center",
      h2("Predicted Probability of Success"),
      div(
        style = "font-size: 48px; font-weight: bold; margin: 20px 0;",
        paste0(round(result$probability * 100, 1), "%")
      ),
      div(
        class = paste0("alert alert-", result$color),
        style = "font-size: 20px; margin: 20px 0;",
        strong(result$recommendation)
      ),
      div(
        class = "text-muted",
        style = "font-size: 16px; margin-top: 15px;",
        result$rationale
      )
    )
  })
  
  # Input summary table
  output$input_table <- renderTable({
    tibble(
      Variable = c("Excitement", "Teaching Quality", "Instructor Like Me", "Sense of Belonging"),
      Value = c(input$excite, input$teach, input$likeme, input$belong)
    )
  }, striped = TRUE, hover = TRUE)
  
  # Metrics table
  output$metrics_table <- renderTable({
    req(model_obj())
    
    model_obj()$metrics %>%
      select(.metric, .estimate) %>%
      mutate(.estimate = round(.estimate, 3)) %>%
      rename(Metric = .metric, Value = .estimate)
  }, striped = TRUE, hover = TRUE)
  
  # Confusion matrix plot
  output$confusion_plot <- renderPlot({
    req(model_obj())
    
    autoplot(model_obj()$conf_mat, type = "heatmap") +
      theme_minimal() +
      labs(title = "Test Set Confusion Matrix") +
      theme(text = element_text(size = 12))
  })
  
  # Coefficients or importance
  output$coef_or_importance <- renderUI({
    req(model_obj())
    
    if (input$model_type == "logistic") {
      coef_tbl <- get_coefficients(model_obj())
      if (!is.null(coef_tbl)) {
        renderTable({
          coef_tbl %>%
            mutate(across(where(is.numeric), ~ round(., 4)))
        }, striped = TRUE, hover = TRUE)()
      } else {
        p("Coefficients not available")
      }
    } else {
      importance_tbl <- get_variable_importance(model_obj())
      if (!is.null(importance_tbl)) {
        renderTable({
          importance_tbl %>%
            mutate(across(where(is.numeric), ~ round(., 4)))
        }, striped = TRUE, hover = TRUE)()
      } else {
        p("Variable importance not available")
      }
    }
  })
  
  # Variable importance plot
  output$importance_plot <- renderPlot({
    req(model_obj())
    
    importance <- get_variable_importance(model_obj())
    
    if (!is.null(importance) && nrow(importance) > 0) {
      importance %>%
        mutate(term = str_remove(term, "survey_first_") %>% str_to_title()) %>%
        ggplot(aes(x = reorder(term, importance), y = importance)) +
        geom_col(fill = "#3498db") +
        coord_flip() +
        labs(
          title = "Variable Importance",
          x = NULL,
          y = "Importance (Absolute Coefficient)"
        ) +
        theme_minimal() +
        theme(text = element_text(size = 12))
    } else {
      ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = "Importance not available", size = 6) +
        theme_void()
    }
  })
}

# ============================================================================
# Run App
# ============================================================================

shinyApp(ui = ui, server = server)

