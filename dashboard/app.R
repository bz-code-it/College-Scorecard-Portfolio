library(shiny)
library(tidyverse)
library(DT)
library(leaflet)
library(rsconnect)
library(plotly)
library(readr)
library(ggplot2)
library(stringr)

institutions <- read_csv("data/institutions_cleaned.csv")
programs <- read_csv("data/programs_cleaned.csv",
                     col_types = cols(CIPCODE = col_character()))

# ---- Constants used by the inputs ----
degree_levels <- c("Certificate", "Associate's", "Bachelor's",
                   "Graduate Only", "Not Classified")
type_levels   <- c("Public", "Private Nonprofit", "Private For-Profit")
earn_min <- floor(min(institutions$MD_EARN_WNE_P10, na.rm = TRUE) / 1000) * 1000
earn_max <- ceiling(max(institutions$MD_EARN_WNE_P10, na.rm = TRUE) / 1000) * 1000
pal <- colorNumeric("viridis", domain = institutions$MD_EARN_WNE_P10)

fmt_money <- function(x) paste0("$", formatC(round(x), format = "d", big.mark = ","))

# ---- UI ----
ui <- navbarPage(
  "Does College Pay Off?",
  
  # ---- Tab 1: Overview ----
  tabPanel("Overview",
           fluidRow(column(10, offset = 1,
                           h2("Does college pay off?"),
                           p("Earning a degree usually means borrowing money. This dashboard uses the",
                             "U.S. Department of Education's College Scorecard to compare what graduates",
                             "owe with what they earn, by school type, state, and field of study."),
                           h4("Questions this dashboard explores"),
                           tags$ul(
                             tags$li("Which types of colleges deliver the best earnings for the debt students take on?"),
                             tags$li("Does the answer change by degree level and by state?"),
                             tags$li("Which bachelor's fields have the highest and lowest earnings one year after completion?")
                           ),
                           h4("The data at a glance"),
                           wellPanel(textOutput("overview_stats")),
                           h4("How to use it"),
                           tags$ul(
                             tags$li(strong("Data Explorer:"), " filter schools by state, school type, degree level,",
                                     " earnings range, and name search; view them in a table, on a map, or in a scatterplot;",
                                     " browse programs by field."),
                             tags$li(strong("Results/Findings:"), " two interactive charts with summaries that update as you change the inputs."),
                             tags$li(strong("About the Project:"), " data source, methods, and limitations.")
                           )
           ))
  ),
  
  # ---- Tab 2: Data Explorer ----
  tabPanel("Data Explorer",
           sidebarLayout(
             sidebarPanel(width = 3,
                          h4("Filter institutions"),
                          selectInput("state", "State / territory",
                                      choices = c("All", sort(unique(institutions$STABBR))),
                                      selected = "All"),
                          radioButtons("type", "School type",
                                       choices = c("All", type_levels), selected = "All"),
                          checkboxGroupInput("degree", "Predominant degree",
                                             choices = degree_levels, selected = degree_levels),
                          sliderInput("earn", "Median earnings 10 years after entry",
                                      min = earn_min, max = earn_max,
                                      value = c(earn_min, earn_max),
                                      step = 1000, pre = "$", sep = ","),
                          textInput("search", "Search institution name", placeholder = "e.g. Illinois")
             ),
             mainPanel(width = 9,
                       tabsetPanel(
                         tabPanel("Institutions table",
                                  br(), textOutput("inst_summary"), br(),
                                  DTOutput("inst_table")),
                         tabPanel("Map",
                                  br(), textOutput("map_summary"), br(),
                                  leafletOutput("inst_map", height = 520)),
                         tabPanel("Earnings vs. debt",
                                  br(), textOutput("scatter_summary"), br(),
                                  plotlyOutput("scatter_plot", height = 480)),
                         tabPanel("Programs table",
                                  br(),
                                  fluidRow(
                                    column(4, selectInput("cred", "Credential level",
                                                          choices = sort(unique(programs$CREDDESC)),
                                                          selected = "Bachelor's Degree")),
                                    column(4, textInput("field_search", "Search fields of study",
                                                        placeholder = "e.g. nursing"))
                                  ),
                                  p(em("Uses the State and School type filters at left. Earnings are median",
                                       "earnings 1 year after completion.")),
                                  textOutput("prog_summary"), br(),
                                  DTOutput("prog_table"))
                       )
             )
           )
  ),
  
  # ---- Tab 3: Results / Findings ----
  tabPanel("Results/Findings",
           fluidRow(column(10, offset = 1,
                           h2("What the data shows"),
                           p("These are descriptive patterns, not causal claims. Use the inputs to see how they change."),
                           
                           h3("1. Debt-to-earnings ratio by degree level and school type"),
                           p("Ratio = median debt of completers divided by median earnings 10 years after entry.",
                             "A ratio of 0.5 means debt is about half of one year's earnings."),
                           checkboxGroupInput("res_types", "School types to compare",
                                              choices = type_levels, selected = type_levels, inline = TRUE),
                           wellPanel(textOutput("box_summary")),
                           plotlyOutput("box_plot", height = 430),
                           hr(),
                           
                           h3("2. Highest- and lowest-earning fields"),
                           p("Median earnings 1 year after completion."),
                           fluidRow(
                             column(5, selectInput("res_cred", "Credential level",
                                                   choices = sort(unique(programs$CREDDESC)),
                                                   selected = "Bachelor's Degree")),
                             column(5, sliderInput("res_min", "Minimum number of schools offering the field",
                                                   min = 5, max = 100, value = 30, step = 5))
                           ),
                           wellPanel(textOutput("field_summary")),
                           plotlyOutput("field_plot", height = 560),
                           hr(),
                           
                           h3("Headline patterns"),
                           tags$ul(
                             tags$li("Public schools have the lowest median debt-to-earnings ratio at each degree level shown;",
                                     " for-profit schools have the highest."),
                             tags$li("For-profit schools cluster at low debt and low earnings, so a low debt balance alone",
                                     " does not mean a good payoff."),
                             tags$li("Among bachelor's fields, engineering fields lead on earnings one year after completion",
                                     " and arts fields trail.")
                           )
           ))
  ),
  
  # ---- Tab 4: About the Project ----
  tabPanel("About the Project",
           fluidRow(column(10, offset = 1,
                           h2("About the project"),
                           p("Created by Brian Zhao for STAT 440 (Fall 2026), Final Portfolio."),
                           h4("Data source"),
                           p("U.S. Department of Education. ", em("College Scorecard: Most Recent Cohorts,
        Institution and Field of Study"), " (data files released September 1, 2026).",
                             tags$a("https://collegescorecard.ed.gov/data/", href = "https://collegescorecard.ed.gov/data/"),
                             ". Also listed at data.gov (license: CC-BY). Accessed December 10, 2026."),
                           h4("Methods (ETL)"),
                           tags$ul(
                             tags$li("Extract: read the institution and field-of-study files, treating PS, PrivacySuppressed, NULL, and NA as missing."),
                             tags$li("Transform: kept about 20 columns, recoded school type and predominant degree, computed a debt-to-earnings ratio, removed program rows with suppressed earnings, and joined school information to programs on UNITID."),
                             tags$li("Load: wrote two small cleaned files that this app reads.")
                           ),
                           h4("Limitations"),
                           tags$ul(
                             tags$li("Suppression: small programs are hidden for privacy, so results describe larger programs."),
                             tags$li("Descriptive, not causal: these data cannot show that a school or field causes higher earnings."),
                             tags$li("Different earnings windows: institution earnings are measured about 10 years after entry; program earnings about 1 year after completion. They are shown in separate charts."),
                             tags$li("Different groups: debt is for students who completed; earnings are for students working and not enrolled, whether or not they completed."),
                             tags$li("Debt comes from federal student loan records (NSLDS) and many schools report the same rounded values (for example, 356 schools report exactly $9,500)."),
                             tags$li("Only institutions with both earnings and debt are included, and the map shows only schools with coordinates.")
                           )
           ))
  )
)

# ---- Server ----
server <- function(input, output, session) {
  
  # ---- Overview ----
  output$overview_stats <- renderText({
    paste0(format(nrow(institutions), big.mark = ","),
           " institutions with both earnings and debt data, in ",
           n_distinct(institutions$STABBR), " states and territories; ",
           format(nrow(programs), big.mark = ","),
           " program records with earnings.")
  })
  
  # ---- Data Explorer: filtered institutions ----
  filtered_inst <- reactive({
    d <- institutions |>
      filter(degree_awarded %in% input$degree,
             MD_EARN_WNE_P10 >= input$earn[1],
             MD_EARN_WNE_P10 <= input$earn[2])
    if (input$state != "All") d <- filter(d, STABBR == input$state)
    if (input$type != "All")  d <- filter(d, school_type == input$type)
    term <- trimws(input$search)
    if (nzchar(term)) d <- filter(d, str_detect(INSTNM, fixed(term, ignore_case = TRUE)))
    d
  })
  
  output$inst_summary <- renderText({
    d <- filtered_inst()
    if (nrow(d) == 0) return("No institutions match these filters.")
    paste0(format(nrow(d), big.mark = ","), " institutions shown. Median earnings: ",
           fmt_money(median(d$MD_EARN_WNE_P10)), ". Median debt: ",
           fmt_money(median(d$GRAD_DEBT_MDN)), ". Median debt-to-earnings ratio: ",
           round(median(d$debt_vs_earning), 2), ".")
  })
  
  output$inst_table <- renderDT({
    d <- filtered_inst() |>
      transmute(Institution = INSTNM, City = CITY, State = STABBR,
                Type = school_type, `Predominant degree` = degree_awarded,
                `Median earnings (10 yr)` = MD_EARN_WNE_P10,
                `Median debt` = GRAD_DEBT_MDN,
                `Debt-to-earnings` = debt_vs_earning)
    datatable(d, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)) |>
      formatCurrency(c("Median earnings (10 yr)", "Median debt"), digits = 0) |>
      formatRound("Debt-to-earnings", 2)
  })
  
  # ---- Map ----
  map_data <- reactive({
    filtered_inst() |> filter(!is.na(LATITUDE), !is.na(LONGITUDE))
  })
  
  output$map_summary <- renderText({
    paste0(format(nrow(map_data()), big.mark = ","), " of ",
           format(nrow(filtered_inst()), big.mark = ","),
           " filtered institutions have map coordinates. Color shows median earnings 10 years after entry; click a dot for details.")
  })
  
  output$inst_map <- renderLeaflet({
    d <- map_data()
    leaflet(d) |>
      addProviderTiles(providers$Esri.WorldStreetMap) |>
      addCircleMarkers(
        lng = ~LONGITUDE, lat = ~LATITUDE, radius = 4, stroke = FALSE,
        fillOpacity = 0.75, color = ~pal(MD_EARN_WNE_P10),
        popup = ~paste0("<b>", htmltools::htmlEscape(INSTNM), "</b><br>",
                        htmltools::htmlEscape(CITY), ", ", STABBR, "<br>",
                        school_type, "<br>Earnings: ", fmt_money(MD_EARN_WNE_P10),
                        "<br>Debt: ", fmt_money(GRAD_DEBT_MDN))
      ) |>
      addLegend("bottomright", pal = pal, values = institutions$MD_EARN_WNE_P10,
                title = "Median earnings<br>(10 yr)", labFormat = labelFormat(prefix = "$"))
  })
  
  # ---- Scatter ----
  output$scatter_summary <- renderText({
    d <- filtered_inst()
    if (nrow(d) < 3) return("Too few institutions match these filters to plot.")
    paste0("Correlation between debt and earnings among the ", format(nrow(d), big.mark = ","),
           " filtered institutions: ", round(cor(d$GRAD_DEBT_MDN, d$MD_EARN_WNE_P10), 2),
           " (descriptive only).")
  })
  
  output$scatter_plot <- renderPlotly({
    d <- filtered_inst()
    req(nrow(d) > 0)
    p <- ggplot(d, aes(x = GRAD_DEBT_MDN, y = MD_EARN_WNE_P10, color = school_type,
                       text = paste0(INSTNM, " (", STABBR, ")"))) +
      geom_point(alpha = 0.5) +
      labs(title = "Earnings vs. debt by school type",
           x = "Median debt of completers ($)",
           y = "Median earnings 10 years after entry ($)",
           color = "School type")
    ggplotly(p, tooltip = c("text", "x", "y"))
  })
  
  # ---- Programs table ----
  filtered_prog <- reactive({
    d <- programs |> filter(CREDDESC == input$cred)
    if (input$state != "All") d <- filter(d, STABBR == input$state)
    if (input$type != "All")  d <- filter(d, school_type == input$type)
    term <- trimws(input$field_search)
    if (nzchar(term)) d <- filter(d, str_detect(CIPDESC, fixed(term, ignore_case = TRUE)))
    d
  })
  
  output$prog_summary <- renderText({
    d <- filtered_prog()
    if (nrow(d) == 0) return("No programs match these filters.")
    paste0(format(nrow(d), big.mark = ","), " programs shown. Median of program earnings: ",
           fmt_money(median(d$EARN_MDN_1YR)), ".")
  })
  
  output$prog_table <- renderDT({
    d <- filtered_prog() |>
      transmute(Institution = INSTNM, State = STABBR, Type = school_type,
                Field = CIPDESC, Credential = CREDDESC,
                `Median earnings (1 yr)` = EARN_MDN_1YR,
                `Graduates counted` = EARN_COUNT_WNE_1YR)
    datatable(d, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)) |>
      formatCurrency("Median earnings (1 yr)", digits = 0)
  })
  
  # ---- Results chart 1: ratio boxplot ----
  box_data <- reactive({
    req(length(input$res_types) > 0)
    institutions |>
      filter(school_type %in% input$res_types,
             degree_awarded %in% c("Certificate", "Associate's", "Bachelor's")) |>
      mutate(degree_awarded = factor(degree_awarded,
                                     levels = c("Certificate", "Associate's", "Bachelor's")))
  })
  
  output$box_summary <- renderText({
    d <- box_data()
    med <- d |>
      group_by(degree_awarded, school_type) |>
      summarize(m = median(debt_vs_earning), n = n(), .groups = "drop")
    best  <- slice_min(med, m, n = 1, with_ties = FALSE)
    worst <- slice_max(med, m, n = 1, with_ties = FALSE)
    paste0("Among ", format(nrow(d), big.mark = ","), " schools shown, the lowest median ratio is ",
           round(best$m, 2), " (", best$school_type, ", ", best$degree_awarded, ", ", best$n,
           " schools) and the highest is ", round(worst$m, 2), " (", worst$school_type, ", ",
           worst$degree_awarded, ", ", worst$n, " schools).")
  })
  
  output$box_plot <- renderPlotly({
    p <- ggplot(box_data(), aes(x = degree_awarded, y = debt_vs_earning, fill = school_type)) +
      geom_boxplot() +
      labs(title = "Debt-to-earnings ratio by degree level and school type",
           x = "Predominant degree", y = "Debt : earnings ratio", fill = "School type")
    ggplotly(p) |> layout(boxmode = "group")
  })
  
  # ---- Results chart 2: top / bottom fields ----
  field_data <- reactive({
    fields <- programs |>
      filter(CREDDESC == input$res_cred) |>
      group_by(CIPDESC) |>
      summarize(median_earn = median(EARN_MDN_1YR), n_schools = n(), .groups = "drop") |>
      filter(n_schools >= input$res_min)
    req(nrow(fields) > 0)
    top    <- fields |> slice_max(median_earn, n = 10, with_ties = FALSE) |> mutate(group = "Highest earnings")
    bottom <- fields |> slice_min(median_earn, n = 10, with_ties = FALSE) |> mutate(group = "Lowest earnings")
    list(all = fields,
         shown = bind_rows(top, bottom) |>
           distinct(CIPDESC, .keep_all = TRUE) |>
           mutate(label = str_trunc(CIPDESC, 45)))
  })
  
  output$field_summary <- renderText({
    f <- field_data()
    hi <- slice_max(f$all, median_earn, n = 1, with_ties = FALSE)
    lo <- slice_min(f$all, median_earn, n = 1, with_ties = FALSE)
    paste0(nrow(f$all), " fields are offered at ", input$res_min, " or more schools. Highest: ",
           hi$CIPDESC, " (", fmt_money(hi$median_earn), ", ", hi$n_schools, " schools). Lowest: ",
           lo$CIPDESC, " (", fmt_money(lo$median_earn), ", ", lo$n_schools, " schools).")
  })
  
  output$field_plot <- renderPlotly({
    d <- field_data()$shown
    p <- ggplot(d, aes(x = reorder(label, median_earn), y = median_earn, fill = group,
                       text = paste0(CIPDESC, "<br>Schools: ", n_schools))) +
      geom_col() +
      coord_flip() +
      labs(title = "Highest- and lowest-earning fields",
           subtitle = "Median earnings 1 year after completion",
           x = NULL, y = "Median earnings ($)", fill = NULL)
    ggplotly(p, tooltip = c("text", "y"))
  })
}

shinyApp(ui, server)

