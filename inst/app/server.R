library(shiny)
library(samplesize)
library(ggplot2)

# ── helpers ──────────────────────────────────────────────────────────────────

safe_n_ttest <- function(...) {
  withCallingHandlers(
    tryCatch(n.ttest(...), error = function(e) NULL),
    warning = function(w) invokeRestart("muffleWarning")
  )
}

safe_n_wilcox <- function(...) {
  withCallingHandlers(
    tryCatch(n.wilcox.ord(...), error = function(e) NULL),
    warning = function(w) invokeRestart("muffleWarning")
  )
}

result_box <- function(label, value) {
  div(
    class = "result-box",
    div(class = "result-label", label),
    div(class = "result-value", value)
  )
}

# ── Server ───────────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  # ── t-Test results ─────────────────────────────────────────────────────────

  ttest_res <- reactive({
    req(input$mean_diff, input$sd1, input$power_t, input$alpha_t)
    sd2_val  <- if (input$design == "unpaired" && input$variance == "unequal") input$sd2 else input$sd1
    k_val    <- if (input$design == "unpaired" && input$fraction == "unbalanced") input$k else 1
    frac_val <- if (input$design == "paired") "balanced" else input$fraction
    var_val  <- if (input$design == "paired") "equal"    else input$variance

    safe_n_ttest(
      power     = input$power_t,
      alpha     = input$alpha_t,
      mean.diff = input$mean_diff,
      sd1       = input$sd1,
      sd2       = sd2_val,
      k         = k_val,
      design    = input$design,
      fraction  = frac_val,
      variance  = var_val
    )
  })

  output$ttest_results <- renderUI({
    res <- ttest_res()
    if (is.null(res)) {
      return(div(class = "alert alert-danger",
                 "Could not compute sample size. Please check your inputs."))
    }
    if (length(res) == 1) {
      # paired design returns only total sample size
      fluidRow(column(4, result_box("Total N (pairs)", res[[1]])))
    } else {
      fluidRow(
        column(4, result_box("Total N", res[[1]])),
        column(4, result_box("Group 1", res[[2]])),
        column(4, result_box("Group 2", res[[3]]))
      )
    }
  })

  output$ttest_power_curve <- renderPlot({
    req(input$mean_diff, input$sd1)
    sd2_val  <- if (input$design == "unpaired" && input$variance == "unequal") input$sd2 else input$sd1
    k_val    <- if (input$design == "unpaired" && input$fraction == "unbalanced") input$k else 1
    frac_val <- if (input$design == "paired") "balanced" else input$fraction
    var_val  <- if (input$design == "paired") "equal"    else input$variance

    powers <- seq(0.50, 0.99, by = 0.01)
    ns <- sapply(powers, function(pw) {
      r <- safe_n_ttest(
        power = pw, alpha = input$alpha_t, mean.diff = input$mean_diff,
        sd1 = input$sd1, sd2 = sd2_val, k = k_val,
        design = input$design, fraction = frac_val, variance = var_val
      )
      if (is.null(r) || length(r) == 0) NA else r[[1]]
    })

    df <- data.frame(power = powers, n = ns)
    df <- df[!is.na(df$n), ]

    ggplot(df, aes(x = power, y = n)) +
      geom_line(color = "#3182ce", linewidth = 1.1) +
      geom_vline(xintercept = input$power_t, linetype = "dashed", color = "#e53e3e", linewidth = 0.8) +
      geom_point(
        data = data.frame(power = input$power_t,
                          n = ifelse(is.null(ttest_res()), NA, ttest_res()[[1]])),
        aes(x = power, y = n), color = "#e53e3e", size = 3
      ) +
      scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
      labs(x = "Power", y = "Total sample size N",
           title = "Power curve") +
      theme_minimal(base_size = 13) +
      theme(panel.grid.minor = element_blank(),
            plot.title = element_text(face = "bold"))
  })

  # ── Wilcoxon category inputs ───────────────────────────────────────────────

  output$cat_inputs <- renderUI({
    n <- as.integer(input$n_cats)
    req(n >= 2)

    header <- fluidRow(
      column(1, tags$b("Cat.")),
      column(1),
      column(5, tags$b("Group A proportion")),
      column(5, tags$b("Group B proportion"))
    )

    p_def <- round((n + 1 - seq_len(n)) / sum(seq_len(n)), 3)
    p_def[n] <- round(1 - sum(p_def[-n]), 3)
    q_def <- round(seq_len(n) / sum(seq_len(n)), 3)
    q_def[n] <- round(1 - sum(q_def[-n]), 3)

    rows <- lapply(seq_len(n), function(i) {
      fluidRow(
        column(1, tags$b(paste0("C", i))),
        column(1),
        column(5, numericInput(paste0("p_", i), NULL,
                               value = p_def[i],
                               min = 0, max = 1, step = 0.01)),
        column(5, numericInput(paste0("q_", i), NULL,
                               value = q_def[i],
                               min = 0, max = 1, step = 0.01))
      )
    })

    tagList(header, rows,
      fluidRow(
        column(6, uiOutput("sum_p_check")),
        column(6, uiOutput("sum_q_check"))
      )
    )
  })

  p_vec <- reactive({
    n <- as.integer(input$n_cats)
    req(n >= 2)
    vals <- sapply(seq_len(n), function(i) {
      v <- input[[paste0("p_", i)]]
      if (is.null(v)) 1 / n else v
    })
    vals
  })

  q_vec <- reactive({
    n <- as.integer(input$n_cats)
    req(n >= 2)
    vals <- sapply(seq_len(n), function(i) {
      v <- input[[paste0("q_", i)]]
      if (is.null(v)) 1 / n else v
    })
    vals
  })

  output$sum_p_check <- renderUI({
    s <- round(sum(p_vec()), 4)
    ok <- abs(s - 1) < 0.001
    style <- if (ok) "color:#276749; font-weight:600" else "color:#c53030; font-weight:600"
    tags$small(tags$span(style = style, paste0("Group A sum: ", s, if (ok) " ✓" else " ✗ (must be 1)")))
  })

  output$sum_q_check <- renderUI({
    s <- round(sum(q_vec()), 4)
    ok <- abs(s - 1) < 0.001
    style <- if (ok) "color:#276749; font-weight:600" else "color:#c53030; font-weight:600"
    tags$small(tags$span(style = style, paste0("Group B sum: ", s, if (ok) " ✓" else " ✗ (must be 1)")))
  })

  # ── Wilcoxon results ───────────────────────────────────────────────────────

  wilcox_res <- reactive({
    p <- p_vec()
    q <- q_vec()
    req(abs(sum(p) - 1) < 0.001, abs(sum(q) - 1) < 0.001)
    safe_n_wilcox(
      power = input$power_w,
      alpha = input$alpha_w,
      t     = input$t_frac,
      p     = p,
      q     = q
    )
  })

  output$wilcox_results <- renderUI({
    res <- wilcox_res()
    if (is.null(res)) {
      return(div(class = "alert alert-danger",
                 "Could not compute sample size. Check that group proportions each sum to 1
                  and that p and q differ (effect must be non-zero)."))
    }
    tagList(
      fluidRow(
        column(4, result_box("Total N", res[[1]])),
        column(4, result_box("Group A  (m)", res[[2]])),
        column(4, result_box("Group B  (n)", res[[3]]))
      )
    )
  })
}
