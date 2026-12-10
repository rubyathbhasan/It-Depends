pacman::p_load(shiny, ggplot2, bslib, dplyr)

# 1. Define the UI

ui <- page_navbar(
  title = "It Depends",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#2c3e50"),
  fillable = FALSE, # single global scrollbar
  header = tagList(
    tags$head(
      tags$style(HTML("
        /* 1. LOAD FONT GLOBALLY IMMEDIATELY */
        @import url('https://fonts.googleapis.com/css2?family=Lexend:wght@400;600&display=swap');

        /* Consistent UX Typography Scale */
        :root {
          --app-font-base: 1rem;       /* 16px standard reading size */
          --app-font-sm: 0.9375rem;   /* 15px secondary / UI body copy */
          --app-font-xs: 0.84rem;     /* ~13.5px tables, captions, footnotes */
          --app-font-md: 1.125rem;    /* 18px subheadings / callout labels */
          --app-font-lg: 1.35rem;     /* ~21.6px section headings */
          --app-font-stat: 1.5rem;    /* 24px prominent metric figures */
          --app-line-height: 1.5;
          --app-letter-spacing: 0em;
        }

        body {
          font-size: var(--app-font-base);
          line-height: var(--app-line-height);
          letter-spacing: var(--app-letter-spacing);
        }

        p, .form-check-label, .control-label, .accordion-body {
          font-size: var(--app-font-sm);
          line-height: var(--app-line-height);
        }

        h4, .card-header {
          font-size: var(--app-font-lg);
          line-height: 1.3;
        }

        h5 {
          font-size: var(--app-font-md);
          line-height: 1.35;
        }

        .app-note, .table, .table th, .table td, .accordion-button {
          font-size: var(--app-font-xs);
          line-height: 1.45;
        }

        .app-note {
          color: #59626a;
          margin-bottom: 0;
        }

        .app-diagram-box {
          text-align: center;
          font-size: var(--app-font-sm);
          line-height: 1.45;
          margin: 10px 0;
          padding: 10px;
          background-color: #f4f6f8;
          border: 1px solid #dce3ea;
          border-radius: 6px;
        }

        .app-diagram-box--lg {
          font-size: var(--app-font-md);
          margin: 15px 0;
          padding: 12px;
        }

        .app-callout-text {
          font-size: var(--app-font-sm);
          line-height: var(--app-line-height);
        }

        .app-callout-highlight {
          font-size: var(--app-font-md);
          font-weight: 600;
        }

        .nav-tabs .nav-link,
        .nav-underline .nav-link {
          font-size: 1.1rem !important;
          line-height: 1.35 !important;
        }

        /* Overadjustment pathway diagram styles */
        .sim-container { background-color: #ffffff; max-width: 720px; margin: 0 auto; padding: 20px; border-radius: 10px; }
        .diagram { position: relative; width: 100%; max-width: 680px; height: 270px; margin: 30px auto; background: #f8fbff; border: 2px solid #e0e6ed; border-radius: 8px; overflow: hidden; }
        .node { position: absolute; width: 150px; padding: 12px 14px; background: #34495e; color: white; border-radius: 8px; font-weight: bold; font-size: var(--app-font-sm); line-height: 1.35; text-align: center; z-index: 2; box-sizing: border-box; }
        #node-bmi { top: 135px; left: 24px; }
        #node-bp { top: 22px; left: 265px; background: #e74c3c; }
        #node-esrd { top: 135px; right: 24px; }
        .sim-svg { position: absolute; top: 0; left: 0; width: 100%; height: 100%; z-index: 1; }
        .sim-line { stroke: #2c3e50; stroke-width: 3.5; transition: all 0.4s ease; }
        .sim-arrow { fill: #2c3e50; transition: all 0.4s ease; }
        .blocked-path { stroke: #bdc3c7; stroke-dasharray: 6, 6; }
        .blocked-arrow { fill: #bdc3c7; }
        .block-x { position: absolute; top: 32px; left: 432px; font-size: var(--app-font-stat); color: #c0392b; font-weight: bold; z-index: 3; }
        .controls-box { text-align: center; margin: 20px 0; padding: 20px; background: #ecf0f1; border-radius: 8px; }
        .stats-box { display: flex; justify-content: space-around; padding: 20px; font-size: var(--app-font-md); border-top: 2px solid #eee; }
        .stat-box { text-align: center; }
        .stat-value { font-size: var(--app-font-stat); font-weight: bold; display: block; margin-top: 5px; transition: color 0.3s; }

        /* dino cursor follower */
        #cursor-follower {
          position: fixed;
          pointer-events: none;
          font-size: 40px;
          z-index: 9999;
          transition: top 0.05s, left 0.05s;
        }
      ")),
      tags$script(HTML("
        $(document).ready(function() {
          $(document).mousemove(function(e) {
            $('#cursor-follower').css({
              left: e.clientX + 15 + 'px',
              top:  e.clientY - 15 + 'px'
            });
          });
        });
      "))
    ),
    div(id = "cursor-follower", "🦖"),
    uiOutput("font_css")
  ),
  # adding a global toggle switch to the navigation bar
  nav_spacer(),
  nav_item(
    div(class = "d-flex align-items-center mt-2",
        checkboxInput("dyslexic_toggle",
                      strong("Dyslexia-friendly view",
                             style = "color: #ffffff; margin-right: 15px; font-family: 'Lexend', sans-serif; font-size: 0.9375rem; letter-spacing: 0.04em;"),
                      value = FALSE)
    )
  ),
  
  # TAB 1: CONFOUNDING BIAS
  # ==========================================
  nav_panel("Confounding",
            navset_card_underline(
              title = "Confounding bias",
              nav_spacer(),
              # -- SUB-TAB 1: Confounding example --
              nav_panel("Confounding example",
                        layout_columns(
                          col_widths = c(3, 6, 3),
                          
                          # COLUMN 1: Definition & Example
                          card(
                            card_header(class = "bg-primary text-white", "What is a Confounder?"),
                            card_body(
                              HTML("
                  <h5>A Confounder needs to fulfill 3 criteria:</h5>
                  <ol>
                    <li>It is associated with the <b>Exposure</b>.</li>
                    <li>It is an independent cause, risk factor, or protective factor of the <b>Outcome</b>.</li>
                    <li>It is <em>not</em> a mediator (not on the causal pathway) between them.</li>
                  </ol>
                  <hr>
                  <h5>Example</h5>
                  <div class='app-diagram-box'>
                    <strong>Smoking</strong> (Confounder)<br>
                    &#8601; &nbsp; &nbsp; &nbsp; &nbsp; &#8600;<br>
                    <strong>Coffee</strong> (Exp) &nbsp; &nbsp; &nbsp; <strong>Heart Disease</strong> (Out)
                  </div>
                  <p>
                    <strong>Smoking is a confounder</strong> because it is associated with heavy coffee drinking (meaning heavy coffee drinkers also tend to smoke), is an independent risk factor for heart disease, and is not on the causal pathway between coffee and heart disease.
                  </p>
                  <hr>
                  <p class='app-note'><em>*Note: This is a fictional dataset simulated for educational purposes. Inspired by classic examples in Gordis Epidemiology (6th Ed).</em></p>
                ")
                            )
                          ),
                          
                          # COLUMN 2: Tables & Plot
                          card(
                            fillable = FALSE,
                            card_header("2x2 Tables & Mathematical Adjustment"),
                            card_body(
                              uiOutput("conf_tables"),
                              hr(),
                              plotOutput("plot_confounding", height = "400px")
                            )
                          ),
                          
                          # COLUMN 3: Analysis Insight & Stratification Toggle
                          card(
                            card_header(class = "bg-primary text-white", "Analysis Insight"),
                            card_body(
                              uiOutput("conf_verdict"),
                              hr(),
                              p(strong("What happens when we stratify the data?")),
                              div(class = "bg-light p-3 rounded border",
                                  checkboxInput("conf_adjust", strong("Stratify Data (Adjust for Smoking)"), value = FALSE)
                              )
                            )
                          )
                        )
              ),
              
              # -- SUB-TAB 2: Risk of Overadjustment--
              nav_panel("Risk of Overadjustment",
                        layout_columns(col_widths = c(12),
                                       card(
                                         card_header(class = "bg-primary text-white", "Direct vs. Indirect Pathways (BMI -> BP -> ESRD)"),
                                         card_body(
                                           div(class = "sim-container",
                                               div(class = "controls-box",
                                                   checkboxInput("adjustToggle",
                                                                 tags$b("Apply Statistical Adjustment for Blood Pressure", style = "color: #c0392b;"),
                                                                 value = FALSE),
                                                   p("Watch how the model changes when we mathematically 'control' for the mediator.", style = "margin-top: 5px;")
                                               ),
                                               uiOutput("diagramUI"),
                                               uiOutput("statsUI"),
                                               p(class = "app-note mt-2",
                                                 "*Note: Illustrative pathway simulation showing how adjusting for a mediator blocks the indirect effect and lowers the observed association.")
                                           )
                                         )
                                       )
                        )
              )
            )
  ),
  
  
  # TAB 2: BERKSON'S PARADOX & SELECTION BIAS
  # ==========================================
  nav_panel("Berkson's / Selection Bias",
            navset_card_underline(
              title = "Selection Bias",
              nav_spacer(),
              # -- SUB-TAB 1: Smoking & Melanoma (Flipped OR) --
              nav_panel("Scenario 1: Flipped OR (Smoking & Melanoma)",
                        layout_columns(col_widths = c(4, 8),
                                       card(
                                         card_header(class = "bg-primary text-white", "Smoking vs. Melanoma"),
                                         card_body(
                                           p("Smoking does not cause melanoma (True OR = 1.0). But smoking causes COPD and heart attacks, which drive hospital admissions. Watch how hospital controls artificially make smoking look protective."),
                                           hr(),
                                           div(class = "bg-light p-3 rounded border",
                                               sliderInput("s1_smoke_rate", "General Public Smoking Rate (%):", min = 5, max = 50, value = 20, step = 5),
                                               sliderInput("s1_hosp_smoke", "Admission Rate for Smokers (due to COPD, etc) (%):", min = 10, max = 80, value = 60, step = 5),
                                               sliderInput("s1_hosp_non", "Admission Rate for Non-Smokers (%):", min = 5, max = 30, value = 10, step = 5)
                                           ),
                                           hr(),
                                           h5("Epidemiological Impact:"),
                                           uiOutput("s1_dynamic_text"),
                                           hr(),
                                           HTML("<p class='app-note'><em>*Note: Fictional simulation demonstrating Berkson's Bias.</em></p>")
                                         )
                                       ),
                                       card(
                                         fillable = FALSE,
                                         card_header("Study Data & Learning Details"),
                                         card_body(
                                           uiOutput("s1_tables"),
                                           hr(),
                                           plotOutput("plot_s1", height = "350px"),
                                           hr(),
                                           accordion(
                                             accordion_panel("The Logic (Artificial Deflation)",
                                                             HTML("<p>When you select hospital controls, you are sampling people admitted for 'other diseases'. Because smoking is a massive driver of 'other diseases' (like heart attacks), your hospital control group is packed with smokers.</p><p>When comparing normal melanoma cases to a control group that is 60% smokers, the math spits out a <strong>spurious negative association</strong>, making smoking look protective.</p>"))
                                           )
                                         )
                                       )
                        )
              ),
              
              # -- SUB-TAB 2: Coffee & Pancreatic Cancer (Heightened OR) --
              nav_panel("Scenario 2: Heightened OR (Coffee & Cancer)",
                        layout_columns(col_widths = c(4, 8),
                                       card(
                                         card_header(class = "bg-primary text-white", "Coffee vs. Pancreatic Cancer"),
                                         card_body(
                                           p("Coffee does not cause pancreatic cancer (True OR = 1.0). In 1981, researchers used GI ulcer patients as hospital controls. Because ulcer patients avoid coffee, watch how the risk is artificially inflated."),
                                           hr(),
                                           div(class = "bg-light p-3 rounded border",
                                               sliderInput("s2_coffee_norm", "Coffee Drinking in General Public (%):", min = 30, max = 90, value = 60, step = 5),
                                               sliderInput("s2_coffee_ulcer", "Coffee Drinking in Ulcer Patients (Controls) (%):", min = 0, max = 50, value = 10, step = 5),
                                               sliderInput("s2_hosp_ulcer", "Hospitalization Rate for Ulcers (%):", min = 10, max = 90, value = 80, step = 5)
                                           ),
                                           hr(),
                                           h5("Epidemiological Impact:"),
                                           uiOutput("s2_dynamic_text"),
                                           hr(),
                                           HTML("<p class='app-note'><em>*Note: Simulation based on the historical design flaw in MacMahon et al. (NEJM 1981).</em></p>")
                                         )
                                       ),
                                       card(
                                         fillable = FALSE,
                                         card_header("Study Data & Learning Details"),
                                         card_body(
                                           uiOutput("s2_tables"),
                                           hr(),
                                           plotOutput("plot_s2", height = "350px"),
                                           hr(),
                                           accordion(
                                             accordion_panel("The Logic (Artificial Inflation)",
                                                             HTML("<p>This mimics the infamous 1981 MacMahon study. The researchers used gastrointestinal (GI) clinic patients as controls. GI ulcer patients actively avoid coffee because it hurts their stomachs.</p><p>By comparing normal cancer cases (who drink regular amounts of coffee) to a control group that drinks almost no coffee, the cases looked like extreme addicts. This created a <strong>spurious positive association</strong>, falsely labeling coffee as a carcinogen.</p>"))
                                           )
                                         )
                                       )
                        )
              ),
              
              # -- SUB-TAB 3: Low Birth Weight (Continuous Collider) --
              nav_panel("Scenario 3: Low Birth Weight (LBW)",
                        layout_columns(col_widths = c(4, 8),
                                       card(
                                         card_header(class = "bg-primary text-white", "The Maternal Smoking Paradox"),
                                         card_body(
                                           HTML("
                                           <h5>Analysis Goal:</h5>
                                           <p>We are analyzing whether <strong>Maternal Smoking (Exposure)</strong> increases the risk of <strong>Lethal Genetic Defects (Outcome)</strong>.</p>
                                           <p>In reality, they are completely independent. However, both smoking and genetic defects independently cause a baby to be born small (Low Birth Weight). Watch what happens when we filter our analysis to look ONLY at LBW babies.</p>
                                           <hr>
                                           "),
                                           div(class = "bg-light p-3 rounded border",
                                               checkboxInput("lbw_filter", strong("Condition on Collider (View ONLY LBW Babies)"), value = FALSE)
                                           ),
                                           hr(),
                                           h5("Analysis View:"),
                                           uiOutput("lbw_dynamic_text"),
                                           hr(),
                                           HTML("<p class='app-note'><em>*Note: Fictional simulation demonstrating the LBW Collider Paradox (Rothman, Modern Epidemiology).</em></p>")
                                         )
                                       ),
                                       card(
                                         fillable = FALSE,
                                         card_header("Scatter Plot: Smoking vs. Lethal Risk"),
                                         card_body(
                                           plotOutput("plot_lbw", height = "450px"),
                                           hr(),
                                           accordion(
                                             accordion_panel("Why does this happen?",
                                                             HTML("<p>If a mother <strong>did not smoke</strong>, but her baby is still Low Birth Weight, the baby must have a severe unmeasured condition (like a devastating genetic defect) to explain the small size.</p><p>By filtering to only LBW babies, we accidentally compare 'otherwise healthy babies of smokers' to 'severely ill babies of non-smokers'. This forces a spurious negative correlation, creating the dangerous illusion that smoking protects against lethal defects.</p>"))
                                           )
                                         )
                                       )
                        )
              )
            )
  ),
  
  
  # TAB 3: COLLIDER BIAS
  # ==========================================
  nav_panel("Collider Bias",
            layout_columns(col_widths = c(4, 8),
                           card(
                             card_header(class = "bg-primary text-white", "What is a Collider?"),
                             card_body(
                               HTML("
                                <h5>The Core Rule:</h5>
                                <p>A Collider is a variable that is <strong>caused by</strong> two other independent variables. If you condition your analysis on a collider (e.g., filtering your dataset), you open a backdoor path and force a spurious correlation between the two original variables.</p>
                                <hr>
                                <div class='app-diagram-box app-diagram-box--lg'>
                                  <strong>Talent</strong> (Var A) &nbsp; &nbsp; &nbsp; &nbsp; <strong>Looks</strong> (Var B)<br>
                                  &#8600; &nbsp; &nbsp; &nbsp; &nbsp; &nbsp; &nbsp; &nbsp; &nbsp; &#8601;<br>
                                  <strong>Actor Status</strong> (Collider)
                                </div>
                                <hr>
                                "),
                               p("Talent and looks have zero correlation at birth. Watch what happens when we only analyze successful actors."),
                               div(class = "bg-light p-3 rounded border",
                                   checkboxInput("col_adjust", strong("Condition on Collider (View Actors Only)"), value = FALSE)
                               ),
                               hr(),
                               h5("Analysis View:"),
                               uiOutput("col_dynamic_text"),
                               hr(),
                               HTML("<p class='app-note'><em>*Note: Fictional dataset simulating M-bias / Collider bias.</em></p>")
                             )
                           ),
                           card(fillable = FALSE, card_body(plotOutput("plot_collider", height = "550px")))
            )
  ),
  
  
  # TAB 4: MEASUREMENT ERROR
  # ==========================================
  nav_panel("Measurement Error",
            layout_columns(col_widths = c(4, 8),
                           card(
                             card_header(class = "bg-primary text-white", "Attenuation to the Null"),
                             card_body(
                               h4("Blood Pressure vs. Stroke Risk"),
                               p("Real-world data collection is rarely perfect. 'Clinical measurement noise' refers to random errors, such as a slightly loose blood pressure cuff, a nervous patient, or a nurse rounding the numbers."),
                               p("Watch how this random noise spreads the data out and hides the true strength of the causal relationship."),
                               hr(),
                               div(class = "bg-light p-3 rounded border",
                                   sliderInput("meas_error", strong("Clinical Measurement Error (Noise/Random Error):"),
                                               min = 0, max = 40, value = 0, step = 5)
                               ),
                               hr(),
                               h5("Analysis View:"),
                               uiOutput("meas_dynamic_text"),
                               hr(),
                               HTML("<p class='app-note'><em>*Note: Fictional simulation of non-differential measurement error.</em></p>")
                             )
                           ),
                           card(fillable = FALSE, card_body(plotOutput("plot_measurement", height = "550px")))
            )
  )
)


# Safe 2x2 Odds Ratio helper
calc_or_safe <- function(tbl) {
  a <- as.numeric(tbl[1, 1])
  b <- as.numeric(tbl[1, 2])
  c <- as.numeric(tbl[2, 1])
  d <- as.numeric(tbl[2, 2])
  
  or <- if (any(c(a, b, c, d) == 0)) {
    # Haldane-Anscombe correction when any cell is zero
    ((a + 0.5) * (d + 0.5)) / ((b + 0.5) * (c + 0.5))
  } else {
    (a * d) / (b * c)
  }
  
  list(tbl = tbl, a = a, b = b, c = c, d = d, or = or, has_zero = any(c(a, b, c, d) == 0))
}

format_or <- function(calc_obj) {
  val <- round(calc_obj$or, 2)
  if (isTRUE(calc_obj$has_zero)) {
    paste0(val, " (0.5 cell adj.)")
  } else {
    as.character(val)
  }
}


# 2. Define the Server Logic

server <- function(input, output, session) {
  plot_base_size <- 14
  
  # Inject lexend font when toggled (scoped cleanly without crushing compact controls)
  output$font_css <- renderUI({
    req(!is.null(input$dyslexic_toggle))
    if (isTRUE(input$dyslexic_toggle)) {
      tags$style(HTML("
        :root {
          --bs-font-sans-serif: 'Lexend', sans-serif !important;
          --bs-body-font-family: 'Lexend', sans-serif !important;
          --bs-heading-font-family: 'Lexend', sans-serif !important;
          --app-line-height: 1.65;
          --app-letter-spacing: 0.04em;
        }

        body, p, h1, h2, h3, h4, h5, h6, .card-body, .accordion-body, .form-check-label {
          font-family: 'Lexend', sans-serif !important;
          letter-spacing: 0.03em;
          line-height: 1.65;
        }
      "))
    } else {
      NULL
    }
  })
  
  # ==========================================
  # TAB 1: CONFOUNDING BIAS
  # ==========================================
  conf_data <- reactive({
    smokers <- data.frame(
      Smoking = rep("Smoker", 3000),
      Coffee = c(rep("Heavy Drinker", 2700), rep("Low/None", 300)),
      HeartDisease = c(rep("Case", 540), rep("Control", 2160), rep("Case", 60), rep("Control", 240))
    )
    non_smokers <- data.frame(
      Smoking = rep("Non-Smoker", 7000),
      Coffee = c(rep("Heavy Drinker", 700), rep("Low/None", 6300)),
      HeartDisease = c(rep("Case", 35), rep("Control", 665), rep("Case", 315), rep("Control", 5985))
    )
    
    df <- rbind(smokers, non_smokers)
    df$Coffee <- factor(df$Coffee, levels = c("Heavy Drinker", "Low/None"))
    df$HeartDisease <- factor(df$HeartDisease, levels = c("Case", "Control"))
    df
  })
  
  conf_calc <- reactive({
    df <- conf_data()
    
    calc_metrics <- function(data) {
      tbl <- table(data$Coffee, data$HeartDisease)
      or_res <- calc_or_safe(tbl)
      a <- or_res$a; b <- or_res$b; c <- or_res$c; d <- or_res$d
      risk_exp <- if ((a + b) > 0) a / (a + b) else NA_real_
      risk_unexp <- if ((c + d) > 0) c / (c + d) else NA_real_
      
      list(tbl = tbl, a = a, b = b, c = c, d = d, or = or_res$or, r_exp = risk_exp, r_unexp = risk_unexp)
    }
    
    list(
      crude = calc_metrics(df),
      smokers = calc_metrics(subset(df, Smoking == "Smoker")),
      non = calc_metrics(subset(df, Smoking == "Non-Smoker"))
    )
  })
  
  output$conf_verdict <- renderUI({
    req(!is.null(input$conf_adjust))
    res <- conf_calc()
    if (isTRUE(input$conf_adjust)) {
      HTML(paste0(
        "<div class='app-callout-text' style='color: #27ae60;'>",
        "<strong>CONFOUNDING REVEALED</strong><br><br>",
        "Once we stratify by smoking status, the coffee association disappears within each stratum: the OR is <strong>",
        round(res$smokers$or, 2), "</strong> among smokers and <strong>",
        round(res$non$or, 2), "</strong> among non-smokers. Coffee is innocent!",
        "</div>"
      ))
    } else {
      HTML(paste0(
        "<div class='app-callout-text' style='color: #c0392b;'>",
        "<strong>SPURIOUS ASSOCIATION</strong><br><br>",
        "Looking at the initial analysis in the middle, heavy coffee drinking appears to be associated with a higher heart disease risk (<strong>Crude OR = ", round(res$crude$or, 2), "</strong>). ",
        "This spurious Odds Ratio appears because smoking status is not considered or adjusted for in the analysis.<br><br>",
        "Because coffee drinkers are disproportionately high in the smoker group (smokers are much more likely to be heavy coffee drinkers), the increased heart disease risk driven by smoking appears to come from coffee drinking, creating a non-causal association between them. ",
        "One way to adjust for smoking status is to stratify the data by smoking groups to separate the effect within each smoking group and check whether the association still holds.",
        "</div>"
      ))
    }
  })
  
  output$conf_tables <- renderUI({
    req(!is.null(input$conf_adjust))
    res <- conf_calc()
    
    build_html_table <- function(title, m, color_class) {
      HTML(paste0(
        "<div style='margin-bottom: 15px;'><strong>", title, "</strong><br>",
        "<table class='table table-sm table-bordered text-center mt-1'>",
        "<tr class='table-light'><th></th><th>Case</th><th>Control</th><th>Total</th><th>Risk (Case/Total)</th></tr>",
        "<tr><th class='text-start'>Exp (Heavy)</th><td>", m$a, "</td><td>", m$b, "</td><td>", m$a + m$b, "</td><td><strong>", round(m$r_exp * 100, 1), "%</strong></td></tr>",
        "<tr><th class='text-start'>Unexp (Low)</th><td>", m$c, "</td><td>", m$d, "</td><td>", m$c + m$d, "</td><td><strong>", round(m$r_unexp * 100, 1), "%</strong></td></tr>",
        "<tr class='table-secondary'><th class='text-start'>Total</th><td>", m$a + m$c, "</td><td>", m$b + m$d, "</td><td>", m$a+m$b+m$c+m$d, "</td><td></td></tr>",
        "</table>",
        "<p class='app-note' style='margin-bottom: 6px;'><em>Legend: <strong>a</strong>=Exp Case, <strong>b</strong>=Exp Ctrl, <strong>c</strong>=Unexp Case, <strong>d</strong>=Unexp Ctrl</em></p>",
        "<p class='", color_class, " mb-0' style='font-size: var(--app-font-sm);'><strong>Odds Ratio = (a &times; d) / (b &times; c)</strong><br>",
        "(", m$a, " &times; ", m$d, ") / (", m$b, " &times; ", m$c, ") = <strong>", round(m$or, 2), "</strong></p></div>"
      ))
    }
    
    if (!isTRUE(input$conf_adjust)) {
      build_html_table("CRUDE ANALYSIS (Unadjusted)", res$crude, "text-danger")
    } else {
      HTML(paste0(
        "<div class='row'>",
        "<div class='col-6'>", build_html_table("STRATUM 1: SMOKERS", res$smokers, "text-success"), "</div>",
        "<div class='col-6'>", build_html_table("STRATUM 2: NON-SMOKERS", res$non, "text-success"), "</div>",
        "</div>"
      ))
    }
  })
  
  output$plot_confounding <- renderPlot({
    req(!is.null(input$conf_adjust))
    df <- conf_data()
    
    if (!isTRUE(input$conf_adjust)) {
      plot_df <- df %>% count(Coffee, HeartDisease) %>%
        group_by(Coffee) %>% mutate(Risk = n / sum(n)) %>% filter(HeartDisease == "Case")
      
      ggplot(plot_df, aes(x = Coffee, y = Risk, fill = Coffee)) +
        geom_bar(stat = "identity", width = 0.5, color="black") +
        scale_fill_manual(values = c("Heavy Drinker" = "#D55E00", "Low/None" = "#999999")) +
        scale_y_continuous(labels = scales::percent, limits = c(0, 0.25)) +
        theme_minimal(base_size = plot_base_size) +
        labs(title = "Crude Heart Disease Risk (Unadjusted)", y = "Absolute Risk (%)", x = "Coffee Consumption") +
        theme(legend.position = "none")
    } else {
      plot_df <- df %>% count(Smoking, Coffee, HeartDisease) %>%
        group_by(Smoking, Coffee) %>% mutate(Risk = n / sum(n)) %>% filter(HeartDisease == "Case")
      
      ggplot(plot_df, aes(x = Coffee, y = Risk, fill = Coffee)) +
        geom_bar(stat = "identity", position = "dodge", color="black", width = 0.6) +
        facet_wrap(~Smoking) +
        scale_fill_manual(values = c("Heavy Drinker" = "#3498db", "Low/None" = "#95a5a6")) +
        scale_y_continuous(labels = scales::percent, limits = c(0, 0.25)) +
        theme_minimal(base_size = plot_base_size) +
        labs(title = "Stratified Heart Disease Risk (Adjusted for Smoking)", y = "Absolute Risk (%)", x = "Coffee Consumption") +
        theme(legend.position = "none", strip.background = element_rect(fill="#2c3e50", color=NA), strip.text = element_text(color="white", face="bold"))
    }
  })
  
  # ==========================================
  # TAB 1 - SUB-TAB 2: OVERADJUSTMENT
  # ==========================================
  overadj_sim <- reactive({
    set.seed(404)
    n <- 5000
    # Realistic BMI (kg/m^2) -> standardized BP (mediator) -> ESRD
    bmi <- pmax(15, rnorm(n, mean = 26, sd = 4.5))
    bp_sd <- 0.12 * (bmi - 26) + rnorm(n, mean = 0, sd = 0.85)
    esrd_liability <- 0.08 * (bmi - 26) + 0.50 * bp_sd + rnorm(n, mean = 0, sd = 1)
    esrd <- rbinom(n, 1, plogis(-2.2 + esrd_liability))
    
    # Models
    m_total <- glm(esrd ~ bmi, family = binomial())
    m_adj <- glm(esrd ~ bmi + bp_sd, family = binomial())
    m_bp <- lm(bp_sd ~ bmi)
    
    b_total <- coef(m_total)[["bmi"]]
    b_adj <- coef(m_adj)[["bmi"]]
    b_bp <- coef(m_adj)[["bp_sd"]]
    slope_bp <- coef(m_bp)[["bmi"]]
    
    or_total <- round(exp(b_total), 2)
    or_adj <- round(exp(b_adj), 2)
    or_bp <- round(exp(b_bp), 2)
    
    # Indirect effect via BP: (BMI -> BP slope) * (BP -> ESRD log-odds)
    indirect_log_or <- slope_bp * b_bp
    or_indirect <- round(exp(indirect_log_or), 2)
    
    list(
      or_total = or_total,
      or_adj = or_adj,
      or_bp = or_bp,
      or_indirect = or_indirect,
      b_total = round(b_total, 3),
      b_adj = round(b_adj, 3),
      indirect_log_or = round(indirect_log_or, 3),
      slope_bp = round(slope_bp, 2),
      mean_bp_low = round(mean(bp_sd[bmi < 25]), 2),
      mean_bp_high = round(mean(bp_sd[bmi >= 25]), 2)
    )
  })
  output$diagramUI <- renderUI({
    req(!is.null(input$adjustToggle))
    is_adj <- isTRUE(input$adjustToggle)
    
    path_class <- ifelse(is_adj, "sim-line blocked-path", "sim-line")
    indirect_label_color <- ifelse(is_adj, "#95a5a6", "#c0392b")
    
    HTML(paste0('
      <div class="diagram">
          <svg class="sim-svg" viewBox="0 0 680 270" preserveAspectRatio="none">
              <defs>
                  <marker id="arrowhead-active" markerWidth="10" markerHeight="7" refX="9" refY="3.5" orient="auto">
                      <polygon points="0 0, 10 3.5, 0 7" class="sim-arrow" />
                  </marker>
                  <marker id="arrowhead-blocked" markerWidth="10" markerHeight="7" refX="9" refY="3.5" orient="auto">
                      <polygon points="0 0, 10 3.5, 0 7" class="blocked-arrow" />
                  </marker>
              </defs>

              <!-- Direct Path: BMI -> ESRD (Always active) -->
              <line x1="174" y1="164" x2="506" y2="164" class="sim-line" marker-end="url(#arrowhead-active)" />
              <text x="340" y="186" font-family="sans-serif" font-size="13" fill="#2c3e50" text-anchor="middle">Direct Effect (BMI &#8594; ESRD)</text>

              <!-- Indirect Path Leg 1: BMI -> BP -->
              <line x1="115" y1="135" x2="265" y2="55" class="', path_class, '" marker-end="url(#arrowhead-', ifelse(is_adj, "blocked", "active"), ')" />
              <!-- Indirect Path Leg 2: BP -> ESRD -->
              <line x1="415" y1="55" x2="565" y2="135" class="', path_class, '" marker-end="url(#arrowhead-', ifelse(is_adj, "blocked", "active"), ')" />

              <text x="498" y="84" font-family="sans-serif" font-size="13" fill="', indirect_label_color, '" text-anchor="start">Indirect via BP</text>
          </svg>

          <!-- Conditional Visual Block X on BP -> ESRD indirect pathway -->
          ', ifelse(is_adj, '<div class="block-x">&#10006;</div>', ''), '

          <!-- Nodes -->
          <div id="node-bmi" class="node">Exposure<br>(BMI)</div>
          <div id="node-bp" class="node">Mediator<br>(Blood Pressure)</div>
          <div id="node-esrd" class="node">Outcome<br>(ESRD)</div>
      </div>
    '))
  })
  output$statsUI <- renderUI({
    req(!is.null(input$adjustToggle))
    is_adj <- isTRUE(input$adjustToggle)
    sim <- overadj_sim()
    
    state_text <- ifelse(is_adj, "Adjusted for BP (Indirect Blocked)", "Unadjusted for BP (Total Effect)")
    state_color <- ifelse(is_adj, "#c0392b", "#27ae60")
    or_value <- ifelse(is_adj, sim$or_adj, sim$or_total)
    
    HTML(paste0('
      <div class="stats-box">
          <div class="stat-box">
              Model State:
              <span class="stat-value" style="color: ', state_color, ';">', state_text, '</span>
          </div>
          <div class="stat-box">
              BMI Odds Ratio (per +1 kg/m&sup2;):
              <span class="stat-value" style="color: #2980b9;">', or_value, '</span>
          </div>
      </div>
      <div class="bg-light p-3 rounded border mt-2" style="font-size: var(--app-font-sm);">
          <strong>How the Math Breaks Down:</strong><br>
          1. <strong>BMI &#8594; BP:</strong> Each +1 kg/m&sup2; shifts BP by <strong>', sim$slope_bp, ' SD</strong> (mean BP: <strong>', sim$mean_bp_low, ' SD</strong> for BMI &lt; 25 vs. <strong>', sim$mean_bp_high, ' SD</strong> for BMI &ge; 25).<br>
          2. <strong>BP &#8594; ESRD:</strong> Holding BMI fixed, +1 SD BP gives an Odds Ratio of <strong>', sim$or_bp, '</strong> for ESRD.<br>
          3. <strong>Indirect path (via BP):</strong> ', sim$slope_bp, ' &times; log(', sim$or_bp, ') = <strong>', sim$indirect_log_or, '</strong> log-odds (indirect OR &approx; <strong>', sim$or_indirect, '</strong>).<br>
          4. <strong>Why adjusting lowers the BMI OR:</strong> Total log-odds (<strong>', sim$b_total, '</strong>, OR = <strong>', sim$or_total, '</strong>) includes both the direct BMI path and the BP path. Conditioning on BP blocks the BP path, leaving mainly the direct effect (log-odds = <strong>', sim$b_adj, '</strong>, OR = <strong>', sim$or_adj, '</strong>).
      </div>
    '))
  })
  
  # ==========================================
  # TAB 2 - SCENARIO 1: SMOKING & MELANOMA
  # ==========================================
  s1_data <- reactive({
    req(!is.null(input$s1_smoke_rate), !is.null(input$s1_hosp_smoke), !is.null(input$s1_hosp_non))
    set.seed(111)
    n <- 20000
    p_smoke <- input$s1_smoke_rate / 100
    smoking <- rbinom(n, 1, p_smoke)
    melanoma <- rbinom(n, 1, 0.05)
    
    p_hosp_smoke <- input$s1_hosp_smoke / 100
    p_hosp_non <- input$s1_hosp_non / 100
    prob_hosp <- ifelse(melanoma == 1, 1.0, ifelse(smoking == 1, p_hosp_smoke, p_hosp_non))
    
    hospitalized <- rbinom(n, 1, prob_hosp)
    data.frame(
      Smoking = factor(smoking, levels = c(1, 0), labels = c("Smoker", "Non-Smoker")),
      Melanoma = factor(melanoma, levels = c(1, 0), labels = c("Case", "Control")),
      Hospitalized = factor(hospitalized, levels = c(1, 0), labels = c("Hospital", "Community"))
    )
  })
  
  s1_calc <- reactive({
    df <- s1_data()
    comm <- calc_or_safe(table(df$Smoking, df$Melanoma))
    
    df_hosp <- subset(df, Hospitalized == "Hospital")
    hosp <- calc_or_safe(table(df_hosp$Smoking, df_hosp$Melanoma))
    
    list(tbl_comm = comm$tbl, tbl_hosp = hosp$tbl, comm = comm, hosp = hosp,
         or_comm = comm$or, or_hosp = hosp$or)
  })
  
  output$s1_dynamic_text <- renderUI({
    res <- s1_calc()
    HTML(paste0(
      "<div class='app-callout-text' style='color: #2c3e50;'><strong>Community True OR: </strong>", format_or(res$comm), " <em>(Independent)</em></div>",
      "<div class='app-callout-highlight' style='color: #c0392b; margin-top: 8px;'><strong>Hospital Sample OR: </strong>", format_or(res$hosp), " (Spurious Protective)</div>"
    ))
  })
  
  output$s1_tables <- renderUI({
    res <- s1_calc()
    HTML(paste0(
      "<div><div class='row'>",
      "<div class='col-6'><strong>Community (True Truth)</strong><br>",
      "<table class='table table-sm table-bordered mt-1'>",
      "<tr class='table-light'><th></th><th>Case (a/c)</th><th>Control (b/d)</th></tr>",
      "<tr><th>Smoker (Exp)</th><td>", res$tbl_comm[1,1], "</td><td>", res$tbl_comm[1,2], "</td></tr>",
      "<tr><th>Non (Unexp)</th><td>", res$tbl_comm[2,1], "</td><td>", res$tbl_comm[2,2], "</td></tr>",
      "</table></div>",
      "<div class='col-6'><strong class='text-danger'>Hospital (Biased)</strong><br>",
      "<table class='table table-sm table-bordered mt-1'>",
      "<tr class='table-light'><th></th><th>Case (a/c)</th><th>Control (b/d)</th></tr>",
      "<tr><th>Smoker (Exp)</th><td>", res$tbl_hosp[1,1], "</td><td>", res$tbl_hosp[1,2], "</td></tr>",
      "<tr><th>Non (Unexp)</th><td>", res$tbl_hosp[2,1], "</td><td>", res$tbl_hosp[2,2], "</td></tr>",
      "</table></div></div></div>"
    ))
  })
  
  output$plot_s1 <- renderPlot({
    df <- s1_data()
    plot_df <- df %>% count(Hospitalized, Melanoma, Smoking) %>% group_by(Hospitalized, Melanoma) %>% mutate(prop = n / sum(n))
    ggplot(plot_df, aes(x = Melanoma, y = prop, fill = Smoking)) + geom_bar(stat = "identity", position = "dodge", color="black", linewidth=0.2) +
      facet_wrap(~Hospitalized) + scale_fill_manual(values = c("Smoker" = "#e74c3c", "Non-Smoker" = "#ecf0f1")) + scale_y_continuous(labels = scales::percent) + theme_minimal(base_size = plot_base_size) +
      labs(title = "Smoking Rate in Melanoma Cases vs Controls", y = "% Smokers", x = "") + theme(legend.position = "bottom", strip.background = element_rect(fill="#34495e", color=NA), strip.text = element_text(color="white", face="bold"))
  })
  
  # ==========================================
  # TAB 2 - SCENARIO 2: COFFEE & CANCER
  # ==========================================
  s2_data <- reactive({
    req(!is.null(input$s2_coffee_norm), !is.null(input$s2_coffee_ulcer), !is.null(input$s2_hosp_ulcer))
    set.seed(222)
    n <- 20000
    cancer <- rbinom(n, 1, 0.02)
    ulcer <- rbinom(n, 1, 0.10)
    p_norm <- input$s2_coffee_norm / 100
    p_ulcer <- input$s2_coffee_ulcer / 100
    coffee <- ifelse(ulcer == 1, rbinom(n, 1, p_ulcer), rbinom(n, 1, p_norm))
    p_hosp_ulcer <- input$s2_hosp_ulcer / 100
    # Bound hospitalization probability strictly within [0, 1]
    prob_hosp <- pmin(1.0, pmax(0.0, ifelse(cancer == 1, 1.0, ifelse(ulcer == 1, p_hosp_ulcer, 0.05))))
    hospitalized <- rbinom(n, 1, prob_hosp)
    data.frame(Coffee = factor(coffee, levels = c(1, 0), labels = c("Drinker", "Non-Drinker")), Cancer = factor(cancer, levels = c(1, 0), labels = c("Case", "Control")), Hospitalized = factor(hospitalized, levels = c(1, 0), labels = c("Hospital", "Community")))
  })
  
  s2_calc <- reactive({
    df <- s2_data()
    comm <- calc_or_safe(table(df$Coffee, df$Cancer))
    df_hosp <- subset(df, Hospitalized == "Hospital")
    hosp <- calc_or_safe(table(df_hosp$Coffee, df_hosp$Cancer))
    list(tbl_comm = comm$tbl, tbl_hosp = hosp$tbl, comm = comm, hosp = hosp,
         or_comm = comm$or, or_hosp = hosp$or)
  })
  
  output$s2_dynamic_text <- renderUI({
    res <- s2_calc()
    HTML(paste0(
      "<div class='app-callout-text' style='color: #2c3e50;'><strong>Community True OR: </strong>", format_or(res$comm), " <em>(Independent)</em></div>",
      "<div class='app-callout-highlight' style='color: #c0392b; margin-top: 8px;'><strong>Hospital Sample OR: </strong>", format_or(res$hosp), " (Spurious Harmful)</div>"
    ))
  })
  
  output$s2_tables <- renderUI({
    res <- s2_calc()
    HTML(paste0(
      "<div><div class='row'>",
      "<div class='col-6'><strong>Community (True Truth)</strong><br>",
      "<table class='table table-sm table-bordered mt-1'>",
      "<tr class='table-light'><th></th><th>Case (a/c)</th><th>Control (b/d)</th></tr>",
      "<tr><th>Coffee (Exp)</th><td>", res$tbl_comm[1,1], "</td><td>", res$tbl_comm[1,2], "</td></tr>",
      "<tr><th>Non (Unexp)</th><td>", res$tbl_comm[2,1], "</td><td>", res$tbl_comm[2,2], "</td></tr>",
      "</table></div>",
      "<div class='col-6'><strong class='text-danger'>Hospital (Biased)</strong><br>",
      "<table class='table table-sm table-bordered mt-1'>",
      "<tr class='table-light'><th></th><th>Case (a/c)</th><th>Control (b/d)</th></tr>",
      "<tr><th>Coffee (Exp)</th><td>", res$tbl_hosp[1,1], "</td><td>", res$tbl_hosp[1,2], "</td></tr>",
      "<tr><th>Non (Unexp)</th><td>", res$tbl_hosp[2,1], "</td><td>", res$tbl_hosp[2,2], "</td></tr>",
      "</table></div></div></div>"
    ))
  })
  
  output$plot_s2 <- renderPlot({
    df <- s2_data()
    plot_df <- df %>% count(Hospitalized, Cancer, Coffee) %>% group_by(Hospitalized, Cancer) %>% mutate(prop = n / sum(n))
    ggplot(plot_df, aes(x = Cancer, y = prop, fill = Coffee)) + geom_bar(stat = "identity", position = "dodge", color="black", linewidth=0.2) +
      facet_wrap(~Hospitalized) + scale_fill_manual(values = c("Drinker" = "#8e44ad", "Non-Drinker" = "#ecf0f1")) + scale_y_continuous(labels = scales::percent) + theme_minimal(base_size = plot_base_size) +
      labs(title = "Coffee Drinking in Cancer Cases vs Controls", y = "% Coffee Drinkers", x = "") + theme(legend.position = "bottom", strip.background = element_rect(fill="#34495e", color=NA), strip.text = element_text(color="white", face="bold"))
  })
  
  # ==========================================
  # TAB 2 - SCENARIO 3: LOW BIRTH WEIGHT
  # ==========================================
  lbw_data <- reactive({
    set.seed(888)
    n <- 1000
    smoking <- runif(n, 0, 20)
    lethal_defect <- rnorm(n, 50, 15)
    birth_weight <- 3800 - (30 * smoking) - (15 * lethal_defect) + rnorm(n, 0, 200)
    is_lbw <- ifelse(birth_weight < 2500, "Low Birth Weight (<2.5kg)", "Normal Weight")
    data.frame(smoking, lethal_defect, birth_weight, is_lbw)
  })
  
  output$lbw_dynamic_text <- renderUI({
    req(!is.null(input$lbw_filter))
    df <- lbw_data()
    if (isTRUE(input$lbw_filter)) {
      df_lbw <- subset(df, is_lbw == "Low Birth Weight (<2.5kg)")
      r_lbw <- if (nrow(df_lbw) > 1) cor(df_lbw$smoking, df_lbw$lethal_defect) else NA_real_
      HTML(paste0("<div class='app-callout-text' style='color: #c0392b;'><strong>SPURIOUS NEGATIVE CORRELATION</strong><br><strong>LBW Babies Only (r = ", round(r_lbw, 2), ")</strong><br><br>Among small babies, higher smoking correlates with <em>lower</em> severe genetic risk. This falsely suggests smoking protects against lethal defects!</div>"))
    } else {
      r_gen <- cor(df$smoking, df$lethal_defect)
      HTML(paste0("<div class='app-callout-text' style='color: #27ae60;'><strong>TRUE INDEPENDENCE</strong><br><strong>All Births (r = ", round(r_gen, 2), ")</strong><br><br>In the total population, a mother's smoking status has no relation to random genetic defects.</div>"))
    }
  })
  
  output$plot_lbw <- renderPlot({
    req(!is.null(input$lbw_filter))
    df <- lbw_data()
    if (isTRUE(input$lbw_filter)) {
      ggplot(subset(df, is_lbw == "Low Birth Weight (<2.5kg)"), aes(x = smoking, y = lethal_defect)) +
        geom_point(color = "#e74c3c", size = 3, alpha = 0.7) +
        geom_smooth(method = "lm", se = FALSE, color = "#c0392b", linewidth = 1.5) +
        theme_minimal(base_size = plot_base_size) +
        labs(x = "Maternal Smoking (Cigarettes/Day)", y = "Unmeasured Lethal Defect (Severity)", title = "View: ONLY Low Birth Weight Babies") +
        coord_cartesian(xlim = c(0, 20), ylim = c(0, 100))
    } else {
      ggplot(df, aes(x = smoking, y = lethal_defect)) +
        geom_point(aes(color = is_lbw), size = 2, alpha = 0.5) +
        geom_smooth(method = "lm", se = FALSE, color = "#2c3e50", linewidth = 1.5) +
        scale_color_manual(values = c("Low Birth Weight (<2.5kg)" = "#e74c3c", "Normal Weight" = "#bdc3c7")) +
        theme_minimal(base_size = plot_base_size) +
        labs(x = "Maternal Smoking (Cigarettes/Day)", y = "Unmeasured Lethal Defect (Severity)", title = "View: All Babies (General Population)") +
        coord_cartesian(xlim = c(0, 20), ylim = c(0, 100)) +
        theme(legend.position = "bottom", legend.title = element_blank())
    }
  })
  
  # ==========================================
  # TAB 3: COLLIDER BIAS
  # ==========================================
  collider_data <- reactive({
    set.seed(99)
    df <- data.frame(talent = rnorm(1000, 50, 15), looks = rnorm(1000, 50, 15))
    df$is_actor <- ifelse((df$talent + df$looks) > 130, "Actor", "General Public")
    df
  })
  
  output$col_dynamic_text <- renderUI({
    req(!is.null(input$col_adjust))
    df_col <- collider_data()
    if (isTRUE(input$col_adjust)) {
      sub_actor <- subset(df_col, is_actor == "Actor")
      r_actor <- if (nrow(sub_actor) > 1) cor(sub_actor$talent, sub_actor$looks) else NA_real_
      HTML(paste0("<div class='app-callout-text' style='color: #d35400;'><strong>SPURIOUS CORRELATION</strong><br><strong>Actors Only (r = ", round(r_actor, 2), ")</strong><br><br>Conditioning on a collider (Actor status) forces the traits to become negatively correlated.</div>"))
    } else {
      r_gen <- cor(df_col$talent, df_col$looks)
      HTML(paste0("<div class='app-callout-text' style='color: #27ae60;'><strong>TRUE INDEPENDENCE</strong><br><strong>General Population (r = ", round(r_gen, 2), ")</strong><br><br>At birth, talent and looks are completely independent.</div>"))
    }
  })
  
  output$plot_collider <- renderPlot({
    req(!is.null(input$col_adjust))
    df_col <- collider_data()
    if (isTRUE(input$col_adjust)) {
      ggplot(subset(df_col, is_actor == "Actor"), aes(x = talent, y = looks)) +
        geom_point(color = "#f39c12", size = 3, alpha = 0.8) +
        geom_smooth(method = "lm", se = FALSE, color = "#d35400", linewidth = 1.5) +
        theme_minimal(base_size = plot_base_size) +
        labs(x = "Acting Talent", y = "Physical Attractiveness") +
        coord_cartesian(xlim = c(0, 100), ylim = c(0, 100))
    } else {
      ggplot(df_col, aes(x = talent, y = looks)) +
        geom_point(color = "#95a5a6", size = 3, alpha = 0.5) +
        geom_smooth(method = "lm", se = FALSE, color = "#2c3e50", linewidth = 1.5) +
        theme_minimal(base_size = plot_base_size) +
        labs(x = "Acting Talent", y = "Physical Attractiveness") +
        coord_cartesian(xlim = c(0, 100), ylim = c(0, 100))
    }
  })
  
  # ==========================================
  # TAB 4: MEASUREMENT ERROR
  # ==========================================
  meas_data <- reactive({
    req(!is.null(input$meas_error))
    set.seed(101)
    true_bp <- rnorm(500, 120, 15)
    true_risk <- 0.5 * true_bp + rnorm(500, 0, 10)
    measured_bp <- true_bp + rnorm(500, 0, input$meas_error)
    data.frame(measured_bp, true_risk)
  })
  
  output$meas_dynamic_text <- renderUI({
    req(!is.null(input$meas_error))
    df <- meas_data()
    model <- lm(true_risk ~ measured_bp, data = df)
    slope <- coef(model)[2]
    
    if (input$meas_error == 0) {
      HTML(paste0("<div class='app-callout-text' style='color: #27ae60;'><strong>PERFECT MEASUREMENT</strong><br><strong>Observed Effect: +", round(slope, 2), "</strong><br><br>With a perfect blood pressure cuff, we see the true steep causal relationship.</div>"))
    } else {
      HTML(paste0("<div class='app-callout-text' style='color: #8e44ad;'><strong>ATTENUATED EFFECT</strong><br><strong>Observed Effect: +", round(slope, 2), "</strong><br><br>As noise increases, the slope flattens out (attenuates toward the null).</div>"))
    }
  })
  
  output$plot_measurement <- renderPlot({
    req(!is.null(input$meas_error))
    df <- meas_data()
    x_lim <- range(c(60, 180, df$measured_bp), na.rm = TRUE)
    y_lim <- range(c(20, 100, df$true_risk), na.rm = TRUE)
    ggplot(df, aes(x = measured_bp, y = true_risk)) +
      geom_point(color = "#009E73", size = 3, alpha = 0.6) +
      geom_smooth(method = "lm", se = FALSE, color = "#2c3e50", linewidth = 1.5) +
      theme_minimal(base_size = plot_base_size) +
      labs(x = "Measured Blood Pressure (with error)", y = "Stroke Risk Score") +
      coord_cartesian(xlim = x_lim, ylim = y_lim)
  })
}

shinyApp(ui = ui, server = server)