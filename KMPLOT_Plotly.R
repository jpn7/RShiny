ui <- fluidPage(
  titlePanel("KM Plot"),
  sidebarLayout(
    sidebarPanel(
      selectInput("sex", "Select Sex:",
                  choices = c("Female" = "F", "Male" = "M"))
    ),
    mainPanel(
      plotlyOutput("km_plot")   # <-- for Plotly plots
    )
  )
)
server <- function(input, output, session) {
  output$km_plot <- renderPlotly({
    data(adtte_os)
    
    # Optional: filter dataset by selected sex
    adtte_os <- adtte_os %>% filter(SEX == input$sex)
    
    # Fit survival model
    surv_fit <- survfit(Surv(AVAL, CNSR) ~ TRTA, data = adtte_os)
    
    # Kaplan–Meier ggplot object with risk table
    p <- ggsurvplot(
      surv_fit,
      pval = TRUE,
      conf.int = TRUE,
      risk.table = TRUE,
      title = paste("Kaplan-Meier Plot by Treatment -", input$sex)
    )
    
    p_plotly <- ggplotly(p$plot)
    
    # Extract survival summary
    surv_summary <- summary(surv_fit)
    
    curve_data <- data.frame(
      time = surv_summary$time,
      surv = surv_summary$surv,
      strata = surv_summary$strata
    )
    curve_data$strata <- sub("^.*=", "", curve_data$strata)
    
    # Create hover info
    adtte_os <- adtte_os %>%
      mutate(
        hover = paste0(
          "USUBJID: ", USUBJID,
          "<br>TRTA: ", TRTA,
          "<br>Time: ", AVAL,
          "<br>SEX: ", SEX
        )
      )
    
    # Interpolate survival to align with curve
    adtte_os <- adtte_os %>%
      group_by(TRTA) %>%
      rowwise() %>%
      mutate(
        surv = approx(
          x = curve_data$time[curve_data$strata == TRTA],
          y = curve_data$surv[curve_data$strata == TRTA],
          xout = AVAL,
          rule = 2
        )$y
      ) %>%
      ungroup()
    
    # Add invisible hover layer
    p_plotly <- p_plotly %>%
      add_trace(
        data = adtte_os,
        x = ~AVAL,
        y = ~surv,
        type = "scatter",
        mode = "markers",
        text = ~hover,
        hoverinfo = "text",
        marker = list(size = 6, opacity = 0),
        name = "Subjects",
        showlegend = FALSE
      )
    
    p_plotly
  })
}
shinyApp(ui, server)

