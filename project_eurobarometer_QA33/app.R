# ======================================================
# Packages
# ======================================================

pacman::p_load(
  tidyverse,        # Data manipulation and visualization
  data.table,       # For faster data manipulation
  stringr,          # String operations
  readr,            # Reading data
  shiny,            # Shiny for creating web applications
  readxl,           # For reading Excel files
  here,             # For path management
  janitor,          # For cleaning column names
  scales,           # For scaling and formatting numbers
  sf,               # For working with spatial data
  rnaturalearth,    # For natural earth map data
  rnaturalearthdata,# Natural Earth data
  leaflet,           # For interactive maps
  writexl           # For export excel
)

# ======================================================
# Import Data
# ======================================================

eurobarometer_raw <- read_excel("eurobarometer_raw.xls")

# ======================================================
# Data Cleaning
# ======================================================

eurobarometer <- eurobarometer_raw

# 1. Use the first row as column names
colnames(eurobarometer) <- as.character(unlist(eurobarometer[1, ]))
eurobarometer <- eurobarometer[-1, ]

# 2. Assign manual column names
colnames(eurobarometer)[1] <- "Countries_Gender_Age_Education"#mix category, causes problems
colnames(eurobarometer)[2:13] <- c(
  "Total", "Better_Income_Professionals", "Income_Caregivers",
  "Better_Training", "Tougher_Regulations", "Stricter_Controls",
  "Social_Involvement", "Less_Pressure", "Prosecution_Abuse",
  "none", "others", "dont_know"
)

# 3. Remove empty columns and rows
eurobarometer <- eurobarometer %>%
  select(where(~ any(!is.na(.) & . != ""))) %>%
  filter(if_any(everything(), ~ !is.na(.) & . != ""))

# 4. Clean the first column's name
names(eurobarometer)[1] <- names(eurobarometer)[1] %>% janitor::make_clean_names()

# 5. Clean numeric columns (columns starting from the third)
eurobarometer_clean <- suppressWarnings(
  eurobarometer %>%
    mutate(across(3:13, ~ {
      x <- as.character(.x)
      x <- trimws(x)
      x <- gsub("%", "", x)
      x <- gsub(",", ".", x)
      x[x %in% c("don't know", "NA", "")] <- NA
      as.numeric(x)
    }))
)

# ======================================================
# Country Mapping (for the countries)
# ======================================================

country_map <- tibble(
  country_code = c(
    "AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR",
    "DE", "EL", "HU", "IE", "IT", "LV", "LT", "LU", "MT", "NL",
    "PL", "PT", "RO", "SK", "SI", "ES", "SE", "TR", "UK", "EU27"
  ),
  map_name = c(
    "Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus",
    "Czechia", "Denmark", "Estonia", "Finland", "France",
    "Germany", "Greece", "Hungary", "Ireland", "Italy",
    "Latvia", "Lithuania", "Luxembourg", "Malta", "Netherlands",
    "Poland", "Portugal", "Romania", "Slovakia", "Slovenia",
    "Spain", "Sweden", "Turkey", "United Kingdom", NA
  )
)

# ======================================================
# Europe Map (without Russia)
# ======================================================

eu_map <- rnaturalearth::ne_countries(
  continent = "Europe",
  scale = "medium",
  returnclass = "sf"
) %>%
  st_as_sf() %>%
  filter(!name %in% c("Russia"))#Turkey, Cyrus can not be find, no matching possible, different solutions cause errors

# ======================================================
# Shiny UI (User Interface)
# ======================================================

ui <- fluidPage(
  titlePanel("Eurobarometer: cross-country comparison – prevention of abuse of older people"),
  
  sidebarLayout(
    sidebarPanel(
      selectizeInput(
        "country_select",
        "Select countries:",
        choices = setNames(
          country_map$country_code[country_map$country_code != "EU27"],
          paste0(
            country_map$country_code[country_map$country_code != "EU27"],
            " – ",
            country_map$map_name[country_map$country_code != "EU27"]
          )
        ),
        multiple = TRUE
      ),
      checkboxInput("select_all_countries", "Select all countries", value = FALSE),
      
      radioButtons(
        "measure_select",
        "Select measure:",
        choices = names(eurobarometer_clean)[3:13]
      )
    ),
    
    mainPanel(
      tags$div(
        leafletOutput("map", height = 400),
        style = "margin-bottom: 20px;"
      ),
      
      tags$div(
        plotOutput("bar_plot", height = 300),
        style = "margin-bottom: 20px;"
      ),
      
      tags$div(
        tableOutput("data_table"),
        style = "border: 1px solid #ccc; padding: 10px; border-radius: 5px;"
      )
    )
  )
)

# ======================================================
# Shiny Server
# ======================================================

server <- function(input, output, session) {
  
  # Checkbox: Select/Unselect all countries
  observe({
    if (input$select_all_countries) {
      all_codes <- country_map$country_code[country_map$country_code != "EU27"]
      updateSelectizeInput(session, "country_select", selected = all_codes)
    } else {
      updateSelectizeInput(session, "country_select", selected = character(0))
    }
  })
  
  # Filtered data for the plot and table
  filtered_data <- reactive({
    req(input$measure_select)
    sel <- input$country_select
    
    df <- eurobarometer_clean %>%
      filter(countries_gender_age_education %in% sel) %>%
      select(
        country_code = countries_gender_age_education,
        value = all_of(input$measure_select)
      )
    
    # Add EU27 data at the bottom
    eu27_row <- eurobarometer_clean %>%
      filter(countries_gender_age_education == "EU27") %>%
      select(
        country_code = countries_gender_age_education,
        value = all_of(input$measure_select)
      )
    
    bind_rows(df, eu27_row) %>%
      mutate(country_code = factor(country_code, levels = c(df$country_code, "EU27")))
  })
  
  # Bar Plot
  output$bar_plot <- renderPlot({
    ggplot(filtered_data(),
           aes(x = country_code, y = value * 100, fill = country_code == "EU27")) +
      geom_col() +
      coord_flip() +
      scale_fill_manual(values = c("lightblue", "gray"), guide = "none") +
      scale_y_continuous(labels = scales::percent_format(scale = 1)) +
      labs(
        x = "Country",
        y = "Percentage",
        title = input$measure_select
      ) +
      theme_minimal() +
      theme(
        axis.text.y = element_text(size = 10),
        axis.title.x = element_text(size = 12),
        axis.title.y = element_text(size = 12)
      )
  })
  
  # Table: Format percentage values and display country info
  output$data_table <- renderTable({
    table_data <- filtered_data()
    
    # Add country code and country name
    table_data <- table_data %>%
      left_join(country_map, by = c("country_code" = "country_code")) %>%
      select(
        "Country Code" = country_code,
        "Country" = map_name,
        everything()
      ) %>%
      mutate(
        across(starts_with("value"), ~ scales::percent(.x, accuracy = 0.1), .names = "{.col}_Percentage")
      ) %>%
      select("Country Code", "Country", ends_with("_Percentage")) %>%
      rename_with(~ "Percentage", ends_with("_Percentage"))
    
    table_data
  })
  
  # Initial map rendering
  output$map <- renderLeaflet({
    leaflet(eu_map) %>%
      addTiles() %>%
      setView(lng = 10, lat = 52, zoom = 4) %>%
      addPolygons(
        layerId = ~name,
        fillColor = "lightblue",
        color = "white",
        weight = 1,
        highlight = highlightOptions(weight = 3, color = "orange", fillOpacity = 0.7),
        label = ~name
      )
  })
  
  # Map color based on selected countries
  observe({
    sel <- input$country_select
    colors <- rep("lightblue", nrow(eu_map))
    
    selected_map_names <- country_map %>%
      filter(country_code %in% sel) %>%
      pull(map_name)
    
    colors[eu_map$name %in% selected_map_names] <- "darkblue"
    
    leafletProxy("map", data = eu_map) %>%
      clearShapes() %>%
      addPolygons(
        layerId = ~name,
        fillColor = colors,
        color = "white",
        weight = 1,
        highlight = highlightOptions(weight = 3, color = "orange", fillOpacity = 0.7),
        label = ~name
      )
  })
  
  # Select country on map click
  observeEvent(input$map_shape_click, {
    clicked <- input$map_shape_click$id
    if (is.null(clicked)) return()
    
    code <- country_map %>%
      filter(map_name == clicked) %>%
      pull(country_code)
    
    if (length(code) == 1 && !is.na(code)) {
      updateSelectizeInput(
        session,
        "country_select",
        selected = unique(c(input$country_select, code))
      )
    }
  })
}

# ======================================================
# Run the App
# ======================================================

shinyApp(ui, server)
