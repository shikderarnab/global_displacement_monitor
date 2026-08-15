library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(readxl)
library(maps)
library(plotly)
library(tidyr)
library(scales)
library(countrycode)

# -----------------------------------------------------------------------------
# Data Ingestion & Data Preparation
# -----------------------------------------------------------------------------
file_path <- "data/IDMC_Internal_Displacement_Conflict-Violence_Disasters.xlsx"

if (!file.exists(file_path)) {
  stop(paste0(
    "Data file not found at '", file_path, "'. ",
    "Make sure the Excel file is placed inside a 'data' folder next to app.R."
  ))
}

# Sheet 1: Flow & Stock Data
clean_data <- read_excel(file_path, sheet = "1_Displacement_data") %>%
  mutate(
    # Raw Numbers
    Disaster_Displacements = ifelse(is.na(`Disaster Internal Displacements`), 0, `Disaster Internal Displacements`),
    Conflict_Displacements = ifelse(is.na(`Conflict Internal Displacements`), 0, `Conflict Internal Displacements`),
    Disaster_Stock = ifelse(is.na(`Disaster Stock Displacement`), 0, `Disaster Stock Displacement`),
    Conflict_Stock = ifelse(is.na(`Conflict Stock Displacement`), 0, `Conflict Stock Displacement`),
    
    # K Scaling (Thousands)
    Disaster_K = round(Disaster_Displacements / 1000, 1),
    Conflict_K = round(Conflict_Displacements / 1000, 1)
  ) %>%
  mutate(Continent = countrycode(ISO3, origin = "iso3c", destination = "continent"))

# Sheet 3: Demographic Breakdown (SADD)
sadd_raw <- read_excel(file_path, sheet = "3_IDPs_SADD_estimates")

sadd_clean <- sadd_raw %>%
  pivot_longer(
    cols = c("0-4", "5-11", "12-17", "18-59", "60+"),
    names_to = "Age_Group",
    values_to = "Count"
  ) %>%
  mutate(
    Count = ifelse(is.na(Count), 0, Count),
    Age_Group = factor(Age_Group, levels = c("0-4", "5-11", "12-17", "18-59", "60+"))
  )

# -----------------------------------------------------------------------------
# User Interface (UI)
# -----------------------------------------------------------------------------
ui <- dashboardPage(
  skin = "red",
  dashboardHeader(title = "Global Displacement Monitor"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Dashboard Overview", tabName = "dashboard", icon = icon("dashboard")),
      menuItem("Detailed Trends", tabName = "analysis", icon = icon("chart-line")),
      menuItem("Demographic Breakdown", tabName = "demographics", icon = icon("users-between-lines"))
    ),
    hr(),
    sliderInput("selected_year", "Select Year:",
                min = 2015, max = 2025, value = 2025, step = 1, sep = "")
  ),
  
  dashboardBody(
    tabItems(
      # -----------------------------------------------------------------------
      # Tab 1: Dashboard Overview
      # -----------------------------------------------------------------------
      tabItem(tabName = "dashboard",
              fluidRow(
                valueBoxOutput("total_displaced_box", width = 3),
                valueBoxOutput("conflict_stock_box", width = 3),
                valueBoxOutput("disaster_stock_box", width = 3),
                valueBoxOutput("top_country_box", width = 3)
              ),
              
              fluidRow(
                box(title = "Global Map: New Disaster Displacements",
                    width = 12, status = "primary", solidHeader = TRUE,
                    plotlyOutput("map_plot", height = "480px"))
              ),
              
              fluidRow(
                box(title = "Top 10 Disaster-Affected Countries",
                    width = 6, status = "danger", solidHeader = TRUE,
                    plotlyOutput("bar_plot", height = "360px")),
                box(title = "🏚️ Cumulative Crisis: Total People Still Displaced",
                    width = 6, status = "warning", solidHeader = TRUE,
                    plotlyOutput("stock_pie_plot", height = "360px"))
              ),
              
              fluidRow(
                box(title = "Top 10 Conflict-Affected Countries",
                    width = 6, status = "primary", solidHeader = TRUE,
                    plotlyOutput("conflict_bar_plot", height = "360px")),
                box(title = "📈 This Year's Impact: Newly Displaced People",
                    width = 6, status = "info", solidHeader = TRUE,
                    plotlyOutput("cause_share_plot", height = "360px"))
              )
      ),
      
      # -----------------------------------------------------------------------
      # Tab 2: Detailed Trends Analysis
      # -----------------------------------------------------------------------
      tabItem(tabName = "analysis",
              fluidRow(
                box(title = textOutput("trend_plot_title"),
                    width = 6, status = "info", solidHeader = TRUE,
                    plotlyOutput("trend_plot", height = "400px")),
                box(title = textOutput("conflict_trend_title"),
                    width = 6, status = "primary", solidHeader = TRUE,
                    plotlyOutput("conflict_trend_asia_plot", height = "400px"))
              ),
              fluidRow(
                box(title = "Disaster vs Conflict New Displacements Comparison",
                    width = 12, status = "primary", solidHeader = TRUE,
                    plotlyOutput("comparison_bar_plot", height = "400px"))
              )
      ),
      
      # -----------------------------------------------------------------------
      # Tab 3: Demographic Breakdown
      # -----------------------------------------------------------------------
      tabItem(tabName = "demographics",
              fluidRow(
                box(width = 4, status = "primary", solidHeader = TRUE, title = "Demographic Options",
                    selectInput("demo_country", "Select Country:",
                                choices = sort(unique(sadd_clean$Country)),
                                selected = "Afghanistan"),
                    selectInput("demo_cause", "Select Cause:",
                                choices = c("Conflict", "Disaster"),
                                selected = "Conflict")
                ),
                valueBoxOutput("children_kpi", width = 4),
                valueBoxOutput("elderly_kpi", width = 4)
              ),
              
              fluidRow(
                box(title = "Age and Sex Distribution of Displaced People",
                    width = 7, status = "danger", solidHeader = TRUE,
                    plotlyOutput("age_sex_plot", height = "380px")),
                box(title = "Male vs Female Displaced Share",
                    width = 5, status = "info", solidHeader = TRUE,
                    plotlyOutput("sex_donut_plot", height = "380px"))
              )
      )
    )
  )
)

# -----------------------------------------------------------------------------
# Server Logic
# -----------------------------------------------------------------------------
server <- function(input, output, session) {
  
  # --- Dynamic Top 5 Asian Countries (based on selected year) ---
  top_asian_countries <- reactive({
    clean_data %>%
      filter(Continent == "Asia", Year == input$selected_year) %>%
      mutate(Total = Disaster_Displacements + Conflict_Displacements) %>%
      arrange(desc(Total)) %>%
      slice(1:5) %>%
      pull(Name)
  })
  
  # --- Dynamic Box Titles for Trend Charts ---
  output$trend_plot_title <- renderText({
    paste0("Disaster Trends – Top 5 Asian Countries (2015–", input$selected_year, ")")
  })
  
  output$conflict_trend_title <- renderText({
    paste0("Conflict Trends – Top 5 Asian Countries (2015–", input$selected_year, ")")
  })
  
  # --- KPI Card 1 ---
  output$total_displaced_box <- renderValueBox({
    total_val <- clean_data %>%
      filter(Year == input$selected_year) %>%
      summarise(val = sum(Disaster_Displacements, na.rm = TRUE)) %>%
      pull(val)
    
    valueBox(
      value = paste0(comma(round(total_val / 1000)), " K"),
      subtitle = HTML(paste0("New Disaster Displacements in ", input$selected_year, "<br><b>Actual:</b> ", comma(round(total_val)), " People")),
      icon = icon("person-walking-arrow-right"),
      color = "red"
    )
  })
  
  # --- KPI Card 2 ---
  output$conflict_stock_box <- renderValueBox({
    conf_stock <- clean_data %>%
      filter(Year == input$selected_year) %>%
      summarise(val = sum(Conflict_Stock, na.rm = TRUE)) %>%
      pull(val)
    
    valueBox(
      value = paste0(comma(round(conf_stock / 1000)), " K"),
      subtitle = HTML(paste0("Ongoing Conflict IDPs (", input$selected_year, ")<br><b>Actual:</b> ", comma(round(conf_stock)), " People")),
      icon = icon("shield-halved"),
      color = "navy"
    )
  })
  
  # --- KPI Card 3 ---
  output$disaster_stock_box <- renderValueBox({
    dis_stock <- clean_data %>%
      filter(Year == input$selected_year) %>%
      summarise(val = sum(Disaster_Stock, na.rm = TRUE)) %>%
      pull(val)
    
    valueBox(
      value = paste0(comma(round(dis_stock / 1000)), " K"),
      subtitle = HTML(paste0("Ongoing Disaster IDPs (", input$selected_year, ")<br><b>Actual:</b> ", comma(round(dis_stock)), " People")),
      icon = icon("house-chimney-crack"),
      color = "orange"
    )
  })
  
  # --- KPI Card 4 ---
  output$top_country_box <- renderValueBox({
    top_c <- clean_data %>%
      filter(Year == input$selected_year) %>%
      arrange(desc(Disaster_Displacements)) %>%
      slice(1) %>%
      pull(Name)
    
    valueBox(
      value = ifelse(length(top_c) > 0, top_c, "N/A"),
      subtitle = paste("Most Impacted Country in", input$selected_year),
      icon = icon("flag"),
      color = "yellow"
    )
  })
  
  # --- Native Plotly Choropleth Map ---
  output$map_plot <- renderPlotly({
    map_df <- clean_data %>% filter(Year == input$selected_year)
    
    plot_geo(map_df) %>%
      add_trace(
        z = ~Disaster_K,
        color = ~Disaster_K,
        colors = c("#ffeda0", "#feb24c", "#f03b20", "#bd0026"),
        locations = ~ISO3,
        text = ~paste0(
          "<b>Country: </b>", Name, "<br>",
          "<b>Displaced: </b>", comma(Disaster_K), " K (", comma(Disaster_Displacements), " People)"
        ),
        hoverinfo = "text"
      ) %>%
      colorbar(
        title = "Displaced (in K)",
        len = 0.8,
        thickness = 15,
        ticksuffix = " K"
      ) %>%
      layout(
        geo = list(
          showframe = FALSE,
          showcoastlines = TRUE,
          projection = list(type = 'natural earth')
        ),
        margin = list(l = 0, r = 0, t = 10, b = 0)
      )
  })
  
  # --- Top 10 Bar Plot ---
  output$bar_plot <- renderPlotly({
    top_countries <- clean_data %>%
      filter(Year == input$selected_year) %>%
      arrange(desc(Disaster_Displacements)) %>%
      head(10)
    
    p <- ggplot(top_countries, aes(
      x = reorder(Name, Disaster_K),
      y = Disaster_K,
      fill = Disaster_K,
      text = paste0(
        "<b>Country: </b>", Name, "<br>",
        "<b>Displaced: </b>", comma(Disaster_K), " K (", comma(Disaster_Displacements), " People)"
      )
    )) +
      geom_bar(stat = "identity", alpha = 0.9) +
      coord_flip() +
      scale_fill_gradient(low = "#feb24c", high = "#bd0026") +
      scale_y_continuous(labels = function(x) paste0(comma(x), " K")) +
      labs(x = NULL, y = "Displaced People (in K)") +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Top 10 Conflict Bar Plot ---
  output$conflict_bar_plot <- renderPlotly({
    top_conflict <- clean_data %>%
      filter(Year == input$selected_year) %>%
      arrange(desc(Conflict_Displacements)) %>%
      head(10)
    
    p <- ggplot(top_conflict, aes(
      x = reorder(Name, Conflict_K),
      y = Conflict_K,
      fill = Conflict_K,
      text = paste0(
        "<b>Country: </b>", Name, "<br>",
        "<b>Displaced: </b>", comma(Conflict_K), " K (", comma(Conflict_Displacements), " People)"
      )
    )) +
      geom_bar(stat = "identity", alpha = 0.9) +
      coord_flip() +
      scale_fill_gradient(low = "#9ecae1", high = "#08519c") +
      scale_y_continuous(labels = function(x) paste0(comma(x), " K")) +
      labs(x = NULL, y = "Displaced People (in K)") +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Donut Chart: Overall Stock Share ---
  output$stock_pie_plot <- renderPlotly({
    stock_summary <- clean_data %>%
      filter(Year == input$selected_year) %>%
      summarise(
        `Conflict IDPs` = sum(Conflict_Stock, na.rm = TRUE),
        `Disaster IDPs` = sum(Disaster_Stock, na.rm = TRUE)
      ) %>%
      pivot_longer(cols = everything(), names_to = "Cause", values_to = "Population") %>%
      mutate(Population_K = round(Population / 1000, 1))
    
    plot_ly(
      stock_summary,
      labels = ~Cause,
      values = ~Population_K,
      type = 'pie', hole = 0.45,
      text = ~paste0("<b>", Cause, ": </b>", comma(Population_K), " K (", comma(Population), " People)"),
      hoverinfo = 'text',
      textinfo = 'label+percent',
      marker = list(colors = c('#3182bd', '#e6550d'))
    ) %>%
      layout(
        showlegend = TRUE,
        margin = list(l = 10, r = 10, t = 10, b = 10)
      )
  })
  
  # --- Donut Chart: Disaster vs Conflict Share of NEW Displacements ---
  output$cause_share_plot <- renderPlotly({
    share_summary <- clean_data %>%
      filter(Year == input$selected_year) %>%
      summarise(
        `Conflict New Displacements` = sum(Conflict_Displacements, na.rm = TRUE),
        `Disaster New Displacements` = sum(Disaster_Displacements, na.rm = TRUE)
      ) %>%
      pivot_longer(cols = everything(), names_to = "Cause", values_to = "Population") %>%
      mutate(Population_K = round(Population / 1000, 1))
    
    plot_ly(
      share_summary,
      labels = ~Cause,
      values = ~Population_K,
      type = 'pie', hole = 0.45,
      text = ~paste0("<b>", Cause, ": </b>", comma(Population_K), " K (", comma(Population), " People)"),
      hoverinfo = 'text',
      textinfo = 'label+percent',
      marker = list(colors = c('#3182bd', '#e6550d'))
    ) %>%
      layout(
        showlegend = TRUE,
        margin = list(l = 10, r = 10, t = 10, b = 10)
      )
  })
  
  # --- Disaster Trend in Asian Countries (dynamic, up to selected year) ---
  output$trend_plot <- renderPlotly({
    timeline_df <- clean_data %>%
      filter(
        Name %in% top_asian_countries(),
        Year <= input$selected_year
      )
    
    p <- ggplot(timeline_df, aes(
      x = Year,
      y = Disaster_K,
      color = Name,
      group = Name,
      text = paste0(
        "<b>Country: </b>", Name, "<br>",
        "<b>Year: </b>", Year, "<br>",
        "<b>Displaced: </b>", comma(Disaster_K), " K (", comma(Disaster_Displacements), " People)"
      )
    )) +
      geom_line(linewidth = 1.2, alpha = 0.85) +
      geom_point(size = 2.5) +
      scale_x_continuous(breaks = 2015:input$selected_year) +
      scale_y_continuous(labels = function(x) paste0(comma(x), " K")) +
      scale_color_brewer(palette = "Set1") +
      labs(
        x = "Year", y = "Displaced People (in K)", color = "Country",
        subtitle = paste0("Top 5 countries selected based on ", input$selected_year, " crisis levels")
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"),
        legend.position = "right",
        panel.grid.minor = element_blank(),
        plot.subtitle = element_text(color = "grey30", face = "italic")
      )
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Conflict Trend in Asian Countries (dynamic, up to selected year) ---
  output$conflict_trend_asia_plot <- renderPlotly({
    timeline_df <- clean_data %>%
      filter(
        Name %in% top_asian_countries(),
        Year <= input$selected_year
      )
    
    p <- ggplot(timeline_df, aes(
      x = Year,
      y = Conflict_K,
      color = Name,
      group = Name,
      text = paste0(
        "<b>Country: </b>", Name, "<br>",
        "<b>Year: </b>", Year, "<br>",
        "<b>Displaced: </b>", comma(Conflict_K), " K (", comma(Conflict_Displacements), " People)"
      )
    )) +
      geom_line(linewidth = 1.2, alpha = 0.85) +
      geom_point(size = 2.5) +
      scale_x_continuous(breaks = 2015:input$selected_year) +
      scale_y_continuous(labels = function(x) paste0(comma(x), " K")) +
      scale_color_brewer(palette = "Set1") +
      labs(
        x = "Year", y = "Displaced People (in K)", color = "Country",
        subtitle = paste0("Top 5 countries selected based on ", input$selected_year, " crisis levels")
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"),
        legend.position = "right",
        panel.grid.minor = element_blank(),
        plot.subtitle = element_text(color = "grey30", face = "italic")
      )
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Disaster vs Conflict Comparison Plot ---
  output$comparison_bar_plot <- renderPlotly({
    top_countries_list <- clean_data %>%
      filter(Year == input$selected_year) %>%
      arrange(desc(Disaster_Displacements)) %>%
      head(8) %>%
      pull(Name)
    
    country_totals <- clean_data %>%
      filter(Year == input$selected_year, Name %in% top_countries_list)
    
    comp_df <- bind_rows(
      country_totals %>% transmute(Name, Cause = "Disaster", Displaced_K = Disaster_K, Actual = Disaster_Displacements),
      country_totals %>% transmute(Name, Cause = "Conflict", Displaced_K = Conflict_K, Actual = Conflict_Displacements)
    )
    
    validate(need(nrow(comp_df) > 0, "No data available to display."))
    
    p <- ggplot(comp_df, aes(
      x = reorder(Name, Displaced_K), y = Displaced_K, fill = Cause,
      text = paste0(
        "<b>Country: </b>", Name, "<br>",
        "<b>Cause: </b>", Cause, "<br>",
        "<b>Displaced: </b>", comma(Displaced_K), " K (", comma(Actual), " People)"
      )
    )) +
      geom_bar(stat = "identity", position = "dodge", alpha = 0.85) +
      coord_flip() +
      scale_fill_manual(values = c("Disaster" = "#e6550d", "Conflict" = "#3182bd")) +
      scale_y_continuous(labels = function(x) paste0(comma(x), " K")) +
      labs(x = NULL, y = "Displaced People (in K)", fill = "Cause") +
      theme_minimal() +
      theme(legend.position = "top")
    
    ggplotly(p, tooltip = "text")
  })
  
  # ---------------------------------------------------------------------------
  # Tab 3: Demographic Server Logic (SADD Data)
  # ---------------------------------------------------------------------------
  filtered_sadd <- reactive({
    sadd_clean %>%
      filter(
        Year == input$selected_year,
        Country == input$demo_country,
        Cause == input$demo_cause,
        Sex %in% c("Male", "Female")
      )
  })
  
  output$children_kpi <- renderValueBox({
    df <- filtered_sadd()
    total_child <- df %>%
      filter(Age_Group %in% c("0-4", "5-11", "12-17")) %>%
      summarise(val = sum(Count, na.rm = TRUE)) %>%
      pull(val)
    
    valueBox(
      value = paste0(comma(round(total_child / 1000, 1)), " K"),
      subtitle = HTML(paste0("Children Affected (0-17 Yrs) in ", input$demo_country, "<br><b>Actual:</b> ", comma(round(total_child)), " People")),
      icon = icon("child"),
      color = "purple"
    )
  })
  
  output$elderly_kpi <- renderValueBox({
    df <- filtered_sadd()
    total_elderly <- df %>%
      filter(Age_Group == "60+") %>%
      summarise(val = sum(Count, na.rm = TRUE)) %>%
      pull(val)
    
    valueBox(
      value = paste0(comma(round(total_elderly / 1000, 1)), " K"),
      subtitle = HTML(paste0("Elderly Affected (60+ Yrs) in ", input$demo_country, "<br><b>Actual:</b> ", comma(round(total_elderly)), " People")),
      icon = icon("person-cane"),
      color = "teal"
    )
  })
  
  output$age_sex_plot <- renderPlotly({
    df <- filtered_sadd() %>%
      mutate(Count_K = round(Count / 1000, 1))
    
    validate(need(nrow(df) > 0, "No demographic data available."))
    
    p <- ggplot(df, aes(x = Age_Group, y = Count_K, fill = Sex,
                        text = paste0("<b>Age Group: </b>", Age_Group, " Yrs<br>",
                                      "<b>Gender: </b>", Sex, "<br>",
                                      "<b>Population: </b>", comma(Count_K), " K (", comma(Count), " People)"))) +
      geom_bar(stat = "identity", position = "dodge", alpha = 0.9) +
      scale_fill_manual(values = c("Female" = "#e7298a", "Male" = "#1b9e77")) +
      scale_y_continuous(labels = function(x) paste0(comma(x), " K")) +
      labs(x = "Age Bracket", y = "Displaced Population (in K)", fill = "Gender") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  output$sex_donut_plot <- renderPlotly({
    df <- filtered_sadd() %>%
      group_by(Sex) %>%
      summarise(Total = sum(Count, na.rm = TRUE), .groups = "drop") %>%
      mutate(Total_K = round(Total / 1000, 1))
    
    validate(need(nrow(df) > 0, "No data available."))
    
    plot_ly(
      df,
      labels = ~Sex,
      values = ~Total_K,
      type = 'pie', hole = 0.45,
      text = ~paste0("<b>", Sex, ": </b>", comma(Total_K), " K (", comma(Total), " People)"),
      hoverinfo = 'text',
      textinfo = 'label+percent',
      marker = list(colors = c('#e7298a', '#1b9e77'))
    ) %>%
      layout(
        showlegend = TRUE,
        margin = list(l = 10, r = 10, t = 10, b = 10)
      )
  })
}

# -----------------------------------------------------------------------------
# Launch Application
# -----------------------------------------------------------------------------
shinyApp(ui = ui, server = server)