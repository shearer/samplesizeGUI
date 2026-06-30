library(shiny)
library(samplesize)
library(ggplot2)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { font-family: 'Helvetica Neue', Arial, sans-serif; background: #f7f8fa; }
      .container-fluid { max-width: 960px; }
      h2.app-title { margin: 24px 0 4px; font-size: 1.7em; color: #1a1a2e; }
      p.app-subtitle { color: #666; margin-bottom: 20px; }
      .nav-tabs > li > a { color: #444; }
      .nav-tabs > li.active > a { color: #1a1a2e; font-weight: 600; }
      .well { background: #fff; border: 1px solid #e0e4ea; border-radius: 8px;
               box-shadow: 0 1px 3px rgba(0,0,0,.06); padding: 20px; }
      .result-box { background: #1a1a2e; color: #fff; border-radius: 8px;
                    padding: 14px 18px; margin-bottom: 10px; }
      .result-label { font-size: .8em; text-transform: uppercase;
                      letter-spacing: .05em; color: #a0aab4; margin-bottom: 2px; }
      .result-value { font-size: 2em; font-weight: 700; }
      .section-header { font-size: .85em; text-transform: uppercase;
                        letter-spacing: .06em; color: #888; margin: 18px 0 8px; border-bottom: 1px solid #eee; padding-bottom: 4px; }
      .shiny-input-container { margin-bottom: 12px; }
      hr { border-color: #eee; }
      .alert-info { background:#e8f4fd; border-color:#bee3f8; color:#2c5282; border-radius:6px; }
    "))
  ),

  div(
    class = "container-fluid",
    h2(class = "app-title", "Sample Size Calculator"),
    p(class = "app-subtitle", "Based on the R package ", tags$code("samplesize"), " by Ralph Scherer"),

    tabsetPanel(
      id = "tabs",

      # ── Tab 1: t-Test ──────────────────────────────────────────────────────
      tabPanel(
        "t-Test",
        br(),
        fluidRow(
          column(
            4,
            wellPanel(
              div(class = "section-header", "Design"),
              selectInput("design", "Design",
                          choices = c("Unpaired" = "unpaired", "Paired" = "paired")),
              conditionalPanel(
                "input.design == 'unpaired'",
                selectInput("fraction", "Allocation",
                            choices = c("Balanced" = "balanced", "Unbalanced" = "unbalanced")),
                selectInput("variance", "Variance",
                            choices = c("Equal" = "equal", "Unequal" = "unequal"))
              ),

              div(class = "section-header", "Effect"),
              numericInput("mean_diff", "Expected mean difference", value = 0.8, step = 0.1),
              numericInput("sd1", "SD group 1", value = 0.83, min = 0.001, step = 0.05),
              conditionalPanel(
                "input.design == 'unpaired' && input.variance == 'unequal'",
                numericInput("sd2", "SD group 2", value = 2.65, min = 0.001, step = 0.05)
              ),
              conditionalPanel(
                "input.design == 'unpaired' && input.fraction == 'unbalanced'",
                sliderInput("k", "Sample size fraction k = n₁/n₂",
                            min = 0.1, max = 2, value = 0.7, step = 0.05)
              ),

              div(class = "section-header", "Error rates"),
              sliderInput("power_t", "Power (1 − β)", min = 0.5, max = 0.99, value = 0.80, step = 0.01),
              sliderInput("alpha_t", "Significance level (α)", min = 0.01, max = 0.20, value = 0.05, step = 0.005)
            )
          ),

          column(
            8,
            uiOutput("ttest_results"),
            br(),
            plotOutput("ttest_power_curve", height = "300px"),
            br(),
            div(
              class = "alert alert-info",
              tags$small(
                tags$b("Reference: "),
                "Bock J., Bestimmung des Stichprobenumfangs für biologische Experimente
                 und kontrollierte klinische Studien. Oldenbourg 1998"
              )
            )
          )
        )
      ),

      # ── Tab 2: Wilcoxon ────────────────────────────────────────────────────
      tabPanel(
        "Wilcoxon-Mann-Whitney (Ordinal)",
        br(),
        fluidRow(
          column(
            4,
            wellPanel(
              div(class = "section-header", "Error rates"),
              sliderInput("power_w", "Power (1 − β)", min = 0.5, max = 0.99, value = 0.80, step = 0.01),
              sliderInput("alpha_w", "Significance level (α)", min = 0.01, max = 0.20, value = 0.05, step = 0.005),

              div(class = "section-header", "Allocation"),
              sliderInput("t_frac", "Fraction t = n₂ / N",
                          min = 0.1, max = 0.9, value = 0.5, step = 0.01),

              div(class = "section-header", "Categories"),
              numericInput("n_cats", "Number of ordered categories", value = 3, min = 2, max = 10, step = 1)
            )
          ),

          column(
            8,
            wellPanel(
              div(class = "section-header", "Category proportions"),
              p(tags$small("Enter the expected proportion for each ordered category in each group.
                            Each column must sum to 1.")),
              uiOutput("cat_inputs")
            ),
            br(),
            uiOutput("wilcox_results"),
            br(),
            div(
              class = "alert alert-info",
              tags$small(
                tags$b("Reference: "),
                "Zhao YD, Rahardja D, Qu Y. Sample size calculation for the
                 Wilcoxon-Mann-Whitney test adjusting for ties.
                 Statistics in Medicine 2008; 27:462–468"
              )
            )
          )
        )
      ),

      # ── Tab 3: About ───────────────────────────────────────────────────────
      tabPanel(
        "About",
        br(),
        fluidRow(
          column(
            8, offset = 2,
            wellPanel(
              h4("About this app"),
              p("This Shiny application provides an interactive interface to the R package ",
                tags$a(href = "https://cran.r-project.org/package=samplesize",
                       tags$code("samplesize"), target = "_blank"),
                " (version ", as.character(packageVersion("samplesize")), ")."),
              h5("Functions covered"),
              tags$ul(
                tags$li(tags$b("n.ttest"), " — sample size for one- and two-sample t-tests
                         (paired/unpaired, balanced/unbalanced, equal/unequal variances)."),
                tags$li(tags$b("n.wilcox.ord"), " — sample size for the two-sided
                         Wilcoxon-Mann-Whitney test with ordered categorical responses,
                         adjusting for ties (Zhao et al. 2008).")
              ),
              h5("Author"),
              p("Package authored by ", tags$b("Ralph Scherer"), ".")
            )
          )
        )
      )
    )
  )
)
