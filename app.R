library(shiny)
library(pwr)
library(ggplot2)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { font-family: 'Helvetica Neue', Arial, sans-serif; background: #f8f9fa; }
      .well { background: #fff; border: 1px solid #dee2e6; border-radius: 6px; box-shadow: none; }
      h3 { font-size: 1.1rem; font-weight: 600; color: #343a40; border-bottom: 2px solid #e9ecef; padding-bottom: 6px; margin-bottom: 14px; }
      .result-box { background: #fff; border: 1px solid #dee2e6; border-radius: 6px; padding: 16px; margin-bottom: 12px; }
      .result-primary { font-size: 2rem; font-weight: 700; color: #212529; line-height: 1.1; }
      .result-label { font-size: 0.78rem; text-transform: uppercase; letter-spacing: 0.05em; color: #6c757d; margin-bottom: 4px; }
      .result-secondary { font-size: 0.9rem; color: #495057; margin-top: 4px; }
      .badge-ok { display:inline-block; background:#d4edda; color:#155724; border-radius:4px; padding:2px 8px; font-size:0.8rem; font-weight:600; }
      .badge-warn { display:inline-block; background:#fff3cd; color:#856404; border-radius:4px; padding:2px 8px; font-size:0.8rem; font-weight:600; }
      .badge-bad { display:inline-block; background:#f8d7da; color:#721c24; border-radius:4px; padding:2px 8px; font-size:0.8rem; font-weight:600; }
      .paragraph-box { background:#f1f3f5; border-left:3px solid #495057; border-radius:0 4px 4px 0; padding:12px 16px; font-size:0.88rem; line-height:1.6; font-style:italic; color:#343a40; }
      .slider-label { font-size: 0.85rem; font-weight: 500; color: #495057; }
      hr { border-color: #e9ecef; }
    "))
  ),

  titlePanel(
    div(style="margin-bottom:4px;",
      h4(style="font-weight:700; color:#212529; margin:0;", "Two-Proportion Power Calculator"),
      p(style="color:#6c757d; font-size:0.85rem; margin:0;", "Two-sided z-test · pwr package")
    )
  ),

  fluidRow(
    # --- Left panel: inputs ---
    column(4,
      wellPanel(
        h3("Proportions"),
        div(class="slider-label", "Control arm rate (p₁)"),
        numericInput("p1", NULL, value=0.50, min=0.01, max=0.99, step=0.01),
        div(class="slider-label", "Intervention arm rate (p₂)"),
        numericInput("p2", NULL, value=0.30, min=0.01, max=0.99, step=0.01),
        uiOutput("abs_diff_ui")
      ),
      wellPanel(
        h3("Study Design"),
        div(class="slider-label", "Enrolled per group"),
        numericInput("n_enrolled", NULL, value=120, min=2, max=10000, step=1),
        div(class="slider-label", "Anticipated missingness (%)"),
        numericInput("missingness", NULL, value=22, min=0, max=99, step=1),
        div(class="slider-label", "Target power (%)"),
        numericInput("target_power", NULL, value=80, min=1, max=99, step=1),
        hr(),
        div(class="slider-label", style="margin-bottom:6px;", "Significance level (α)"),
        selectInput("alpha", NULL,
                    choices=c("0.01"=0.01, "0.05"=0.05, "0.10"=0.10),
                    selected=0.05)
      )
    ),

    # --- Right panel: outputs ---
    column(8,
      fluidRow(
        column(4, div(class="result-box",
          div(class="result-label", "Cohen's h"),
          div(class="result-primary", textOutput("cohens_h")),
          div(class="result-secondary", textOutput("h_bench"))
        )),
        column(4, div(class="result-box",
          div(class="result-label", "Evaluable per group"),
          div(class="result-primary", textOutput("n_evaluable")),
          div(class="result-secondary", textOutput("n_evaluable_note"))
        )),
        column(4, div(class="result-box",
          div(class="result-label", "Achieved power"),
          div(class="result-primary", textOutput("achieved_power")),
          uiOutput("power_badge")
        ))
      ),

      fluidRow(
        column(6, div(class="result-box",
          div(class="result-label", "Required evaluable (target power)"),
          div(class="result-primary", textOutput("n_required")),
          div(class="result-secondary", textOutput("n_required_note"))
        )),
        column(6, div(class="result-box",
          div(class="result-label", "Enrollment needed for target power"),
          div(class="result-primary", textOutput("n_enroll_needed")),
          div(class="result-secondary", textOutput("enroll_delta"))
        ))
      ),

      div(class="result-box",
        h3("Draft paragraph"),
        div(class="paragraph-box", textOutput("paragraph"))
      ),

      div(class="result-box",
        h3("Power curve — enrolled n vs. achieved power"),
        plotOutput("power_curve", height="260px")
      ),

      div(class="result-box",
        h3("Sensitivity — power by p₁ and p₂"),
        plotOutput("heatmap", height="260px")
      )
    )
  )
)

server <- function(input, output, session) {

  # Core reactive calculations
  calc <- reactive({
    p1 <- input$p1
    p2 <- input$p2
    miss <- input$missingness / 100
    n_enrolled <- input$n_enrolled
    alpha <- as.numeric(input$alpha)
    target_power <- input$target_power / 100

    req(p1 != p2)

    h <- abs(ES.h(p1, p2))
    n_evaluable <- floor(n_enrolled * (1 - miss))
    achieved <- pwr.2p.test(h=h, n=n_evaluable, sig.level=alpha, alternative="two.sided")$power
    n_required <- ceiling(pwr.2p.test(h=h, power=target_power, sig.level=alpha, alternative="two.sided")$n)
    n_enroll_needed <- ceiling(n_required / (1 - miss))

    list(h=h, n_evaluable=n_evaluable, achieved=achieved,
         n_required=n_required, n_enroll_needed=n_enroll_needed,
         p1=p1, p2=p2, miss=miss, alpha=alpha,
         target_power=target_power, n_enrolled=n_enrolled)
  })

  output$abs_diff_ui <- renderUI({
    diff <- abs(input$p1 - input$p2) * 100
    div(class="result-secondary", style="margin-top:-8px; margin-bottom:10px; color:#6c757d; font-size:0.82rem;",
        sprintf("Absolute difference: %.0f percentage points", diff))
  })

  output$cohens_h <- renderText({
    sprintf("%.3f", calc()$h)
  })

  output$h_bench <- renderText({
    h <- calc()$h
    if (h < 0.20) "Negligible effect"
    else if (h < 0.50) "Small–medium effect"
    else if (h < 0.80) "Medium–large effect"
    else "Large effect"
  })

  output$n_evaluable <- renderText({
    as.character(calc()$n_evaluable)
  })

  output$n_evaluable_note <- renderText({
    c <- calc()
    sprintf("%.0f enrolled × %.0f%% retention", c$n_enrolled, (1-c$miss)*100)
  })

  output$achieved_power <- renderText({
    sprintf("%.1f%%", calc()$achieved * 100)
  })

  output$power_badge <- renderUI({
    achieved <- calc()$achieved
    target <- calc()$target_power
    if (achieved >= target) {
      div(class="badge-ok", sprintf("≥ %.0f%% target ✓", target*100))
    } else if (achieved >= target - 0.05) {
      div(class="badge-warn", sprintf("%.1f pp below target", (target - achieved)*100))
    } else {
      div(class="badge-bad", sprintf("%.1f pp below target ✗", (target - achieved)*100))
    }
  })

  output$n_required <- renderText({
    as.character(calc()$n_required)
  })

  output$n_required_note <- renderText({
    c <- calc()
    sprintf("for %.0f%% power at α=%.2f", c$target_power*100, c$alpha)
  })

  output$n_enroll_needed <- renderText({
    as.character(calc()$n_enroll_needed)
  })

  output$enroll_delta <- renderText({
    c <- calc()
    delta <- c$n_enroll_needed - c$n_enrolled
    if (delta > 0) sprintf("Enroll %d more per group", delta)
    else if (delta < 0) sprintf("%d per group above minimum", abs(delta))
    else "Exactly at minimum"
  })

  output$paragraph <- renderText({
    c <- calc()
    sprintf(
      "Sample size was calculated using a two-proportion z-test (R pwr package, pwr.2p.test). Assuming event rates of %.0f%% and %.0f%% in the control and intervention arms (absolute difference %d percentage points; Cohen's h = %.2f), %d evaluable participants per group are required to achieve %.0f%% power at two-sided \u03b1 = %.2f. Enrollment of %d participants per group (n = %d total) accounts for approximately %.0f%% anticipated incomplete response or missing data.",
      c$p1*100, c$p2*100,
      round(abs(c$p1-c$p2)*100),
      c$h,
      c$n_required,
      c$target_power*100,
      c$alpha,
      c$n_enroll_needed,
      c$n_enroll_needed*2,
      c$miss*100
    )
  })

  output$power_curve <- renderPlot({
    c <- calc()
    ns <- seq(20, max(300, c$n_enroll_needed * 1.5), by=2)
    evaluable <- floor(ns * (1 - c$miss))
    powers <- sapply(evaluable, function(n) {
      tryCatch(pwr.2p.test(h=c$h, n=max(n,2), sig.level=c$alpha, alternative="two.sided")$power, error=function(e) NA)
    })

    df <- data.frame(n=ns, power=powers*100)

    ggplot(df, aes(x=n, y=power)) +
      geom_line(color="#495057", linewidth=1) +
      geom_hline(yintercept=c$target_power*100, linetype="dashed", color="#dc3545", linewidth=0.7) +
      geom_vline(xintercept=c$n_enrolled, linetype="dashed", color="#0d6efd", linewidth=0.7) +
      geom_point(data=data.frame(n=c$n_enrolled, power=c$achieved*100),
                 aes(x=n, y=power), color="#0d6efd", size=3) +
      annotate("text", x=c$n_enrolled, y=max(powers*100, na.rm=TRUE)*0.88,
               label=sprintf("Current\nn=%d\n%.1f%% power", c$n_enrolled, c$achieved*100),
               color="#0d6efd", size=3, hjust=-0.1) +
      annotate("text", x=max(ns)*0.98, y=c$target_power*100+2,
               label=sprintf("Target: %.0f%%", c$target_power*100),
               color="#dc3545", size=3, hjust=1) +
      scale_y_continuous(limits=c(0, 100), breaks=seq(0,100,20)) +
      labs(x="Enrolled per group", y="Power (%)") +
      theme_minimal(base_size=12) +
      theme(panel.grid.minor=element_blank(), plot.background=element_rect(fill="white", color=NA))
  })

  output$heatmap <- renderPlot({
    c <- calc()
    p1s <- seq(0.10, 0.90, by=0.05)
    p2s <- seq(0.10, 0.90, by=0.05)
    grid <- expand.grid(p1=p1s, p2=p2s)
    grid <- grid[grid$p1 != grid$p2, ]
    grid$power <- mapply(function(p1, p2) {
      h <- abs(ES.h(p1, p2))
      tryCatch(pwr.2p.test(h=h, n=c$n_evaluable, sig.level=c$alpha, alternative="two.sided")$power * 100,
               error=function(e) NA)
    }, grid$p1, grid$p2)

    ggplot(grid, aes(x=p1, y=p2, fill=power)) +
      geom_tile() +
      geom_point(data=data.frame(p1=c$p1, p2=c$p2),
                 aes(x=p1, y=p2), color="white", size=3, shape=4, stroke=2, inherit.aes=FALSE) +
      scale_fill_gradientn(
        colors=c("#f8d7da","#fff3cd","#d4edda"),
        values=c(0, 0.5, 1),
        limits=c(0,100), name="Power (%)") +
      scale_x_continuous(labels=scales::percent, breaks=seq(0.1,0.9,0.2)) +
      scale_y_continuous(labels=scales::percent, breaks=seq(0.1,0.9,0.2)) +
      labs(x="Control arm rate (p₁)", y="Intervention arm rate (p₂)") +
      theme_minimal(base_size=12) +
      theme(panel.grid=element_blank(), plot.background=element_rect(fill="white", color=NA))
  })
}

shinyApp(ui, server)
