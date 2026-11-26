library(shiny)
library(dplyr)
library(ggplot2)

# ---- Made-up clinic data (no real patients) ----
set.seed(2026)

departments <- c("General OPD", "Maternity", "Pediatrics",
                 "Dental", "Laboratory", "Emergency")
n_visits <- 1500

visits <- tibble(
  visit_id   = 1:n_visits,
  date       = sample(seq(as.Date("2026-01-01"), as.Date("2026-11-25"), by = "day"),
                      n_visits, replace = TRUE),
  department = sample(departments, n_visits, replace = TRUE,
                      prob = c(0.35, 0.15, 0.15, 0.10, 0.15, 0.10)),
  sex        = sample(c("Female", "Male"), n_visits, replace = TRUE,
                      prob = c(0.56, 0.44)),
  age_group  = sample(c("0-4", "5-17", "18-39", "40-59", "60+"), n_visits,
                      replace = TRUE, prob = c(0.18, 0.20, 0.32, 0.20, 0.10)),
  visit_type = sample(c("New", "Revisit"), n_visits, replace = TRUE,
                      prob = c(0.65, 0.35)),
  outcome    = sample(c("Treated and discharged", "Referred", "Admitted"),
                      n_visits, replace = TRUE, prob = c(0.78, 0.12, 0.10))
) |>
  mutate(
    avg_wait = case_when(
      department == "Emergency"  ~ 15,
      department == "Laboratory" ~ 35,
      department == "Maternity"  ~ 40,
      TRUE                       ~ 30
    ),
    wait_minutes = round(pmax(5, rnorm(n_visits, mean = avg_wait, sd = 12)))
  ) |>
  select(-avg_wait)

outcomes <- c("Treated and discharged", "Referred", "Admitted")
age_levels <- c("0-4", "5-17", "18-39", "40-59", "60+")

# ---- User interface ----
ui <- fluidPage(
  titlePanel("Clinic Patient Visits Dashboard"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      dateRangeInput("dates", "Date range:",
                     start = min(visits$date), end = max(visits$date),
                     min = min(visits$date), max = max(visits$date)),
      selectInput("dept", "Department:", choices = c("All", departments)),
      checkboxGroupInput("outcome", "Outcome:",
                         choices = outcomes, selected = outcomes),
      downloadButton("download", "Download filtered data"),
      hr(),
      helpText("All data in this dashboard is made up for demonstration.")
    ),
    mainPanel(
      width = 9,
      fluidRow(
        column(4, wellPanel(h5("Total visits"), h3(textOutput("total")))),
        column(4, wellPanel(h5("Average wait (minutes)"), h3(textOutput("avg_wait")))),
        column(4, wellPanel(h5("Admission rate"), h3(textOutput("admit_rate"))))
      ),
      tabsetPanel(
        tabPanel("Monthly trend", plotOutput("trend", height = 350)),
        tabPanel("By department", plotOutput("by_dept", height = 350)),
        tabPanel("Wait times",    plotOutput("waits", height = 350)),
        tabPanel("Age and sex",   plotOutput("age_sex", height = 350)),
        tabPanel("Data", br(), tableOutput("table"))
      )
    )
  )
)

# ---- Server ----
server <- function(input, output) {
  
  filtered <- reactive({
    d <- visits |>
      filter(date >= input$dates[1],
             date <= input$dates[2],
             outcome %in% input$outcome)
    if (input$dept != "All") d <- d |> filter(department == input$dept)
    d
  })
  
  output$total <- renderText(format(nrow(filtered()), big.mark = ","))
  
  output$avg_wait <- renderText({
    d <- filtered()
    if (nrow(d) == 0) "-" else as.character(round(mean(d$wait_minutes), 1))
  })
  
  output$admit_rate <- renderText({
    d <- filtered()
    if (nrow(d) == 0) "-" else paste0(round(100 * mean(d$outcome == "Admitted"), 1), "%")
  })
  
  output$trend <- renderPlot({
    validate(need(nrow(filtered()) > 0, "No data for these filters."))
    filtered() |>
      mutate(month = as.Date(format(date, "%Y-%m-01"))) |>
      count(month) |>
      ggplot(aes(month, n)) +
      geom_line(colour = "#2c7fb8", linewidth = 1) +
      geom_point(colour = "#2c7fb8", size = 2) +
      labs(title = "Visits per month", x = NULL, y = "Visits") +
      theme_minimal(base_size = 14)
  })
  
  output$by_dept <- renderPlot({
    validate(need(nrow(filtered()) > 0, "No data for these filters."))
    filtered() |>
      count(department) |>
      ggplot(aes(reorder(department, n), n)) +
      geom_col(fill = "#2c7fb8") +
      coord_flip() +
      labs(title = "Visits by department", x = NULL, y = "Visits") +
      theme_minimal(base_size = 14)
  })
  
  output$waits <- renderPlot({
    validate(need(nrow(filtered()) > 0, "No data for these filters."))
    ggplot(filtered(), aes(department, wait_minutes)) +
      geom_boxplot(fill = "#a6cee3") +
      labs(title = "Waiting time by department", x = NULL, y = "Minutes") +
      theme_minimal(base_size = 14)
  })
  
  output$age_sex <- renderPlot({
    validate(need(nrow(filtered()) > 0, "No data for these filters."))
    filtered() |>
      mutate(age_group = factor(age_group, levels = age_levels)) |>
      count(age_group, sex) |>
      ggplot(aes(age_group, n, fill = sex)) +
      geom_col(position = "dodge") +
      scale_fill_manual(values = c(Female = "#e31a1c", Male = "#1f78b4")) +
      labs(title = "Visits by age group and sex", x = "Age group",
           y = "Visits", fill = NULL) +
      theme_minimal(base_size = 14)
  })
  
  output$table <- renderTable({
    filtered() |>
      arrange(desc(date)) |>
      head(20) |>
      mutate(date = format(date))
  })
  
  output$download <- downloadHandler(
    filename = function() paste0("clinic_visits_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)