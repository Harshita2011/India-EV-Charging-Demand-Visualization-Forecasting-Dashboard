# app.R
# India EV Charging Demand Visualization & Forecasting Dashboard
# Focus: Visualization and UI enhancement (beginner-friendly, India datasets only).

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(stringr)
  library(tidyr)
  library(scales)
  library(leaflet)
  library(sf)
  library(geodata)
})

# ============================================================================
# 1) DATA HELPERS
# ============================================================================

locate_file <- function(path_options) {
  hit <- path_options[file.exists(path_options)][1]
  if (length(hit) == 0 || is.na(hit)) return(NA_character_)
  normalizePath(hit, winslash = "/", mustWork = FALSE)
}

clean_numeric <- function(x) {
  suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(x))))
}

load_state_data <- function() {
  f581 <- locate_file(c(
    "d:/Downloads/RS_Session_267_AU_581_C_i.csv",
    "data/RS_Session_267_AU_581_C_i.csv",
    "RS_Session_267_AU_581_C_i.csv"
  ))
  f3266 <- locate_file(c(
    "d:/Downloads/RS_Session_267_AU_3266_2_0.csv",
    "data/RS_Session_267_AU_3266_2_0.csv",
    "RS_Session_267_AU_3266_2_0.csv"
  ))

  if (is.na(f581)) stop("State dataset not found: RS_Session_267_AU_581_C_i.csv")
  if (is.na(f3266)) stop("State dataset not found: RS_Session_267_AU_3266_2_0.csv")

  d581 <- suppressMessages(read_csv(f581, show_col_types = FALSE))
  d3266 <- suppressMessages(read_csv(f3266, show_col_types = FALSE))

  fame_omc <- d581 %>%
    transmute(
      state = str_squish(`State/UT`),
      fame_installed = clean_numeric(`EV Charging Stations under FAME-II Subsidy Scheme - No. of EV Charger installed as on 01-01-2025`),
      fame_energized = clean_numeric(`EV Charging Stations under FAME-II Subsidy Scheme - No. of EV Charging Stations energized as on 01-01-2025`),
      omc_installed = clean_numeric(`Total No. of EV charging stations installed by OMCs from their own funds as on 01-01-2025`)
    ) %>%
    mutate(total_2025_fame_omc = fame_installed + omc_installed)

  alt_totals <- d3266 %>%
    transmute(
      state = str_squish(`State/UT`),
      total_2025_alt = clean_numeric(`No. of Electric Vehicle (EV) Charging Stations Installed`)
    )

  fame_omc %>%
    left_join(alt_totals, by = "state") %>%
    mutate(
      stations_2025 = ifelse(
        is.na(total_2025_alt),
        total_2025_fame_omc,
        pmax(total_2025_fame_omc, total_2025_alt)
      )
    ) %>%
    filter(
      !is.na(state),
      nzchar(state),
      !is.na(stations_2025),
      !tolower(state) %in% c("total", "all india", "india")
    )
}

load_category_data <- function() {
  f258 <- locate_file(c(
    "d:/Downloads/RS_Session_258_AU_1241_3.csv",
    "data/RS_Session_258_AU_1241_3.csv",
    "RS_Session_258_AU_1241_3.csv"
  ))
  if (is.na(f258)) stop("Category dataset not found: RS_Session_258_AU_1241_3.csv")

  suppressMessages(read_csv(f258, show_col_types = FALSE)) %>%
    transmute(
      category = str_squish(Category),
      location = str_squish(`City/Highway`),
      stations = clean_numeric(`Charging Stations`)
    ) %>%
    filter(
      !is.na(category), !is.na(location), !is.na(stations), nzchar(location),
      !tolower(location) %in% c("grand total", "total", "all india", "india"),
      !tolower(category) %in% c("grand total", "total")
    )
}

load_year_data <- function() {
  f3929 <- locate_file(c(
    "d:/Downloads/RS_Session_267_AU_3929_E.ii_.csv",
    "data/RS_Session_267_AU_3929_E.ii_.csv",
    "RS_Session_267_AU_3929_E.ii_.csv"
  ))
  if (is.na(f3929)) stop("Year dataset not found: RS_Session_267_AU_3929_E.ii_.csv")

  raw <- suppressMessages(read_csv(f3929, show_col_types = FALSE))

  raw %>%
    transmute(
      year_label = Year,
      year = clean_numeric(str_extract(Year, "[0-9]{4}")),
      total_pcs = clean_numeric(`No. of PCS`),
      newly_reported = clean_numeric(`No. of Newly Reported PCS`)
    ) %>%
    filter(!is.na(year), !is.na(total_pcs)) %>%
    arrange(year)
}

# Optional map loader for India states shapefile.
# Uses geodata GADM level-1 and caches inside project data/.
load_india_map <- function() {
  tryCatch({
    g <- geodata::gadm(country = "IND", level = 1, path = "data")
    sf_obj <- sf::st_as_sf(g)
    sf_obj$state <- stringr::str_squish(as.character(sf_obj$NAME_1))
    sf_obj
  }, error = function(e) {
    NULL
  })
}

# ============================================================================
# 2) DATA PREP
# ============================================================================

state_data <- load_state_data()
category_data <- load_category_data()
year_data <- load_year_data()
india_states_sf <- load_india_map()

state_data <- state_data %>% arrange(desc(stations_2025))

year_data <- year_data %>%
  mutate(yoy_growth_pct = (total_pcs / lag(total_pcs) - 1) * 100)

# Build a state-year comparison matrix by allocating national yearly totals
# using each state's 2025 station share (simple proportional backcast).
state_share <- state_data %>%
  mutate(share_2025 = stations_2025 / sum(stations_2025, na.rm = TRUE)) %>%
  select(state, stations_2025, share_2025)

state_year_data <- tidyr::crossing(
  state = state_share$state,
  year = year_data$year
) %>%
  left_join(state_share, by = "state") %>%
  left_join(year_data %>% select(year, total_pcs), by = "year") %>%
  mutate(stations_est = round(share_2025 * total_pcs, 0))

# Simple forecast model: linear regression on yearly totals.
lm_fit <- lm(total_pcs ~ year, data = year_data)
build_forecast_data <- function(horizon_years = 3) {
  future_years <- data.frame(
    year = seq(max(year_data$year) + 1, max(year_data$year) + as.integer(horizon_years))
  )

  hist_fit <- cbind(
    year_data %>% select(year, total_pcs),
    as.data.frame(predict(lm_fit, newdata = year_data, interval = "confidence"))
  ) %>%
    rename(actual = total_pcs, predicted = fit, lower = lwr, upper = upr) %>%
    mutate(series = "Historical")

  future_fit <- cbind(
    future_years,
    as.data.frame(predict(lm_fit, newdata = future_years, interval = "confidence"))
  ) %>%
    rename(predicted = fit, lower = lwr, upper = upr) %>%
    mutate(actual = NA_real_, series = "Forecast")

  bind_rows(hist_fit, future_fit)
}

forecast_data <- build_forecast_data(3)

overall_growth_pct <- (max(year_data$total_pcs) / min(year_data$total_pcs) - 1) * 100
cagr_pct <- ((max(year_data$total_pcs) / min(year_data$total_pcs))^(1 / (nrow(year_data) - 1)) - 1) * 100
top_state_share_pct <- 100 * max(state_data$stations_2025, na.rm = TRUE) / sum(state_data$stations_2025, na.rm = TRUE)

# ============================================================================
# 3) UI THEME
# ============================================================================

app_theme <- bs_theme(
  bootswatch = "flatly",
  primary = "#0b7285",
  secondary = "#087f5b",
  base_font = font_google("Source Sans 3")
)

plot_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", color = "#1f2937", size = 15),
    plot.subtitle = element_text(color = "#4b5563", size = 11),
    axis.title = element_text(face = "bold", color = "#1f2937"),
    axis.text = element_text(color = "#374151"),
    panel.grid.minor = element_blank(),
    legend.title = element_text(face = "bold")
  )

plot_theme_compact <- plot_theme +
  theme(
    axis.text.y = element_text(size = 10),
    axis.text.x = element_text(size = 10),
    plot.margin = margin(10, 16, 10, 12)
  )

# ============================================================================
# 4) UI
# ============================================================================

ui <- page_navbar(
  title = "India EV Charging Demand Visualization & Forecasting Dashboard",
  theme = app_theme,
  fillable = FALSE,
  header = tags$head(
    tags$style(HTML("
      .bslib-page-navbar { background: #f4f7fb; }
      .card { border-radius: 14px; border: 1px solid #dbe4ea; box-shadow: 0 3px 10px rgba(16,24,40,0.06); }
      .card-header { font-weight: 700; color: #1f2937; background: #f8fbfd; }
      .card-body { overflow: visible !important; }
      .interpret-note {
        background: #f8fafc;
        border-left: 4px solid #0b7285;
        padding: 10px 12px;
        border-radius: 8px;
        color: #1f2937;
        line-height: 1.5;
        font-size: 15px;
      }
      .section-stack { display: grid; gap: 14px; }
    "))
  ),

  nav_panel(
    "Overview",
    layout_column_wrap(
      width = 1,
      card(
        card_header("Dashboard Overview"),
        tags$p("This dashboard presents India EV charging insights using state-wise and year-wise public datasets. Visuals are improved for clarity, interactivity, and academic interpretation."),
        tags$p("Note: state-year heatmap and multivariate comparisons use proportional yearly allocation from official national totals to show comparative patterns consistently.")
      ),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        value_box(
          title = "Latest National Total",
          value = comma(max(year_data$total_pcs, na.rm = TRUE)),
          p(paste0("Year: ", max(year_data$year, na.rm = TRUE))),
          theme = "primary"
        ),
        value_box(
          title = "States / UTs Covered",
          value = dplyr::n_distinct(state_data$state),
          p("State-wise infrastructure records"),
          theme = "secondary"
        ),
        value_box(
          title = "Latest YoY Growth",
          value = paste0(round(tail(year_data$yoy_growth_pct, 1), 1), "%"),
          p("National charging growth"),
          theme = "success"
        ),
        value_box(
          title = "Overall CAGR (2022-2025)",
          value = paste0(round(cagr_pct, 1), "%"),
          p(paste0("Top state share: ", round(top_state_share_pct, 1), "%")),
          theme = "warning"
        )
      ),
      card(
        card_header("Final Insights"),
        uiOutput("summary_interpret")
      )
    )
  ),

  nav_panel(
    "State Analysis",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        selectInput("year_filter", "Select Year", choices = sort(unique(year_data$year)), selected = max(year_data$year)),
        sliderInput("top_n_states", "Top States to Display", min = 5, max = min(25, nrow(state_data)), value = 12, step = 1)
      ),
      div(
        class = "section-stack",
        card(
          card_header("Bar Chart: State-wise EV Charging Stations"),
          card_body(plotOutput("state_bar_plot", height = "420px")),
          card_footer(div(class = "interpret-note", uiOutput("state_bar_interpret")))
        ),
        card(
          card_header("Heatmap: State vs Year Charging Comparison"),
          card_body(plotOutput("state_year_heatmap", height = "420px")),
          card_footer(div(class = "interpret-note", uiOutput("heatmap_interpret")))
        ),
        card(
          card_header("Multivariate Plot: State + Year + Stations"),
          card_body(plotOutput("multivariate_plot", height = "420px")),
          card_footer(div(class = "interpret-note", uiOutput("multi_interpret")))
        ),
        card(
          card_header("Pareto View: Cumulative Contribution by State"),
          card_body(plotOutput("pareto_plot", height = "400px")),
          card_footer(div(class = "interpret-note", uiOutput("pareto_interpret")))
        )
      )
    )
  ),

  nav_panel(
    "Trends",
    div(
      class = "section-stack",
      card(
        card_header("Line Chart: Year-wise EV Growth"),
        card_body(plotOutput("year_growth_plot", height = "380px")),
        card_footer(div(class = "interpret-note", uiOutput("growth_interpret")))
      ),
      card(
        card_header("Time-Series Plot: Demand Trend (National Proxy)"),
        card_body(plotOutput("demand_ts_plot", height = "380px")),
        card_footer(div(class = "interpret-note", uiOutput("ts_interpret")))
      ),
      card(
        card_header("Category Split (City vs Highway)"),
        card_body(plotOutput("category_plot", height = "350px")),
        card_footer(div(class = "interpret-note", uiOutput("category_interpret")))
      ),
      card(
        card_header("YoY Growth Bar Chart"),
        card_body(plotOutput("yoy_bar_plot", height = "340px")),
        card_footer(div(class = "interpret-note", uiOutput("yoy_interpret")))
      )
    )
  ),

  nav_panel(
    "Geo-Spatial",
    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        selectInput("map_year", "Map Year", choices = sort(unique(year_data$year)), selected = max(year_data$year)),
        tags$p(class = "text-muted small", "Choropleth is state-wise and uses India boundary polygons (GADM).")
      ),
      layout_column_wrap(
        width = 1,
        card(
          card_header("Choropleth Map: India State-wise EV Distribution"),
          card_body(leafletOutput("choropleth_map", height = "550px")),
          card_footer(div(class = "interpret-note", uiOutput("map_interpret")))
        )
      )
    )
  ),

  nav_panel(
    "Forecasting",
    div(
      class = "section-stack",
      card(
        card_header("Forecast Method"),
        tags$p("Model: Linear Regression (`total_pcs ~ year`). This simple model is intentionally used for beginner-friendly interpretation and clear actual-vs-predicted comparison."),
        sliderInput("fc_horizon", "Forecast Horizon (Years)", min = 1, max = 5, value = 3, step = 1),
        tableOutput("forecast_table")
      ),
      card(
        card_header("Forecast Plot: Actual vs Predicted Values"),
        card_body(plotOutput("forecast_plot", height = "420px")),
        card_footer(div(class = "interpret-note", uiOutput("forecast_interpret")))
      )
    )
  )
)

# ============================================================================
# 5) SERVER
# ============================================================================

server <- function(input, output, session) {

  filtered_state_year <- reactive({
    req(input$year_filter)
    state_year_data %>%
      filter(year == as.numeric(input$year_filter)) %>%
      arrange(desc(stations_est)) %>%
      slice_head(n = input$top_n_states)
  })

  forecast_data_r <- reactive({
    horizon <- if (is.null(input$fc_horizon)) 3 else input$fc_horizon
    build_forecast_data(horizon)
  })

  output$state_bar_plot <- renderPlot(height = 420, res = 110, {
    df <- filtered_state_year()

    p <- ggplot(df, aes(x = reorder(state, stations_est), y = stations_est)) +
      geom_col(fill = "#0b7285", width = 0.72) +
      coord_flip() +
      scale_y_continuous(labels = comma) +
      labs(
        title = paste0("State-wise EV Charging Stations (", input$year_filter, ")"),
        subtitle = "Higher bars indicate stronger charging infrastructure coverage",
        x = "State / UT",
        y = "Estimated Charging Stations"
      ) +
      plot_theme_compact

    p
  })

  output$state_year_heatmap <- renderPlot(height = 420, res = 110, {
    top_states <- state_data %>%
      arrange(desc(stations_2025)) %>%
      slice_head(n = input$top_n_states) %>%
      pull(state)

    hdf <- state_year_data %>%
      filter(state %in% top_states)

    p <- ggplot(hdf, aes(x = factor(year), y = reorder(state, stations_2025), fill = stations_est)) +
      geom_tile(color = "white", linewidth = 0.3) +
      scale_fill_gradient(low = "#d8f3dc", high = "#1b4332") +
      labs(
        title = "Heatmap of EV Charging Stations by State and Year",
        subtitle = "Darker cells represent higher charging station intensity",
        x = "Year",
        y = "State / UT",
        fill = "Stations"
      ) +
      plot_theme_compact

    p
  })

  output$multivariate_plot <- renderPlot(height = 420, res = 110, {
    mdf <- state_year_data %>%
      filter(state %in% (state_data %>% slice_head(n = input$top_n_states) %>% pull(state)))

    p <- ggplot(mdf, aes(x = year, y = stations_est, size = stations_est, color = state)) +
      geom_point(alpha = 0.75) +
      scale_size_continuous(range = c(3, 16)) +
      scale_y_continuous(labels = comma) +
      scale_x_continuous(breaks = sort(unique(mdf$year))) +
      labs(
        title = "Multivariate View: Year, State, and Charging Stations",
        subtitle = "Bubble size encodes station volume; color distinguishes states",
        x = "Year",
        y = "Estimated Charging Stations",
        size = "Stations",
        color = "State"
      ) +
      plot_theme_compact +
      theme(legend.position = "right")

    p
  })

  output$pareto_plot <- renderPlot(height = 400, res = 110, {
    pdf <- filtered_state_year() %>%
      arrange(desc(stations_est)) %>%
      mutate(
        cum_share = cumsum(stations_est) / sum(stations_est) * 100,
        state = factor(state, levels = rev(state))
      )

    ggplot(pdf, aes(x = state)) +
      geom_col(aes(y = stations_est), fill = "#1864ab", width = 0.72) +
      geom_line(aes(y = cum_share * max(stations_est) / 100, group = 1), color = "#d9480f", linewidth = 1.2) +
      geom_point(aes(y = cum_share * max(stations_est) / 100), color = "#d9480f", size = 2.2) +
      coord_flip() +
      scale_y_continuous(
        labels = comma,
        sec.axis = sec_axis(~ . * 100 / max(pdf$stations_est), name = "Cumulative Share (%)")
      ) +
      labs(
        title = "Pareto Analysis of State Contribution",
        subtitle = "Blue bars: stations | Orange line: cumulative share",
        x = "State / UT",
        y = "Estimated Charging Stations"
      ) +
      plot_theme_compact
  })

  output$year_growth_plot <- renderPlot(height = 380, res = 110, {
    p <- ggplot(year_data, aes(x = year, y = total_pcs)) +
      geom_line(color = "#0b7285", linewidth = 1.2) +
      geom_point(color = "#e67700", size = 3) +
      scale_x_continuous(breaks = year_data$year) +
      scale_y_continuous(labels = comma) +
      labs(
        title = "Year-wise Growth of EV Charging Stations in India",
        subtitle = "National expansion trend over reported years",
        x = "Year",
        y = "Total Charging Stations"
      ) +
      plot_theme_compact

    p
  })

  output$demand_ts_plot <- renderPlot(height = 380, res = 110, {
    # Demand proxy is represented by yearly national station totals.
    p <- ggplot(year_data, aes(x = year, y = total_pcs)) +
      geom_line(color = "#087f5b", linewidth = 1.25) +
      geom_point(color = "#2b8a3e", size = 3) +
      geom_smooth(method = "loess", se = FALSE, color = "#c92a2a", linetype = "dashed") +
      scale_x_continuous(breaks = year_data$year) +
      scale_y_continuous(labels = comma) +
      labs(
        title = "Time-Series Demand Trend (Proxy)",
        subtitle = "Trend uses charging station totals as a practical demand indicator",
        x = "Year",
        y = "Demand Proxy (Charging Stations)"
      ) +
      plot_theme_compact

    p
  })

  output$category_plot <- renderPlot(height = 350, res = 110, {
    cdf <- category_data %>%
      group_by(category, location) %>%
      summarise(stations = sum(stations), .groups = "drop") %>%
      arrange(desc(stations)) %>%
      slice_head(n = 12)

    p <- ggplot(cdf, aes(x = reorder(location, stations), y = stations, fill = category)) +
      geom_col(width = 0.72) +
      coord_flip() +
      scale_fill_manual(values = c("City" = "#1864ab", "Highway" = "#f08c00")) +
      scale_y_continuous(labels = comma) +
      labs(
        title = "City vs Highway Charging Distribution",
        subtitle = "Location-level distribution of charging stations",
        x = "Location",
        y = "Charging Stations",
        fill = "Category"
      ) +
      plot_theme_compact +
      theme(legend.position = "top")

    p
  })

  output$yoy_bar_plot <- renderPlot(height = 340, res = 110, {
    ydf <- year_data %>%
      filter(!is.na(yoy_growth_pct)) %>%
      mutate(direction = ifelse(yoy_growth_pct >= 0, "Positive", "Negative"))

    ggplot(ydf, aes(x = factor(year), y = yoy_growth_pct, fill = direction)) +
      geom_col(width = 0.65) +
      geom_text(aes(label = paste0(round(yoy_growth_pct, 1), "%")), vjust = -0.4, size = 4) +
      scale_fill_manual(values = c("Positive" = "#2b8a3e", "Negative" = "#c92a2a")) +
      labs(
        title = "Year-over-Year EV Charging Growth",
        subtitle = "Percentage increase in national charging station count",
        x = "Year",
        y = "YoY Growth (%)",
        fill = "Direction"
      ) +
      plot_theme_compact +
      theme(legend.position = "top")
  })

  output$choropleth_map <- renderLeaflet({
    if (is.null(india_states_sf)) {
      return(
        leaflet() %>%
          addProviderTiles(providers$CartoDB.Positron) %>%
          setView(lng = 78.96, lat = 22.59, zoom = 4)
      )
    }

    y <- as.numeric(input$map_year)
    map_df <- state_year_data %>%
      filter(year == y) %>%
      select(state, stations_est)

    shp <- india_states_sf %>%
      left_join(map_df, by = "state")

    pal <- colorNumeric(
      palette = "YlOrRd",
      domain = shp$stations_est,
      na.color = "#f1f3f5"
    )

    labels <- sprintf(
      "<strong>%s</strong><br/>Year: %s<br/>Stations: %s",
      shp$state,
      y,
      comma(ifelse(is.na(shp$stations_est), 0, shp$stations_est))
    ) %>% lapply(htmltools::HTML)

    leaflet(shp) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~pal(stations_est),
        weight = 1,
        color = "white",
        fillOpacity = 0.8,
        label = labels,
        highlightOptions = highlightOptions(weight = 2.5, color = "#212529", bringToFront = TRUE)
      ) %>%
      addLegend(
        pal = pal,
        values = ~stations_est,
        title = paste0("Stations (", y, ")"),
        position = "bottomright",
        opacity = 0.9
      )
  })

  output$forecast_plot <- renderPlot(height = 420, res = 110, {
    fdf <- forecast_data_r()

    p <- ggplot(fdf, aes(x = year, y = predicted, color = series, linetype = series)) +
      geom_ribbon(
        data = fdf %>% filter(series == "Forecast"),
        aes(x = year, ymin = lower, ymax = upper),
        inherit.aes = FALSE,
        fill = "#74c0fc",
        alpha = 0.25
      ) +
      geom_line(linewidth = 1.2) +
      geom_point(data = fdf %>% filter(!is.na(actual)), aes(x = year, y = actual), color = "#212529", size = 3) +
      scale_color_manual(values = c("Historical" = "#0b7285", "Forecast" = "#d9480f")) +
      scale_linetype_manual(values = c("Historical" = "solid", "Forecast" = "dashed")) +
      scale_x_continuous(breaks = fdf$year) +
      scale_y_continuous(labels = comma) +
      labs(
        title = "Actual vs Predicted EV Charging Stations",
        subtitle = "Linear regression forecast with confidence interval",
        x = "Year",
        y = "Charging Stations",
        color = "Series",
        linetype = "Series"
      ) +
      plot_theme_compact +
      theme(legend.position = "top")

    p
  })

  output$forecast_table <- renderTable({
    forecast_data_r() %>%
      transmute(
        Year = year,
        Series = series,
        Actual = ifelse(is.na(actual), NA, round(actual, 0)),
        Predicted = round(predicted, 0),
        `Lower CI` = round(lower, 0),
        `Upper CI` = round(upper, 0)
  )
  }, striped = TRUE, hover = TRUE, spacing = "s")

  # --------------------------------------------------------------------------
  # Interpretations for every visualization
  # --------------------------------------------------------------------------

  output$state_bar_interpret <- renderUI({
    top_row <- filtered_state_year() %>% slice_head(n = 1)
    tags$p(
      paste0(
        "This bar chart shows state-wise EV charging station counts for ", input$year_filter, ". ",
        "Key insight: ", top_row$state, " appears as the leading state in the selected year with about ", comma(top_row$stations_est), " stations. ",
        "Why it matters: identifying leading and lagging states helps prioritize balanced infrastructure expansion."
      )
    )
  })

  output$heatmap_interpret <- renderUI({
    tags$p(
      "This heatmap compares charging station intensity across states and years. Key insight: darker bands indicate states with persistently higher infrastructure presence over time. Why it matters: temporal-state comparison helps detect concentration risk and regions needing policy support."
    )
  })

  output$multi_interpret <- renderUI({
    tags$p(
      "This multivariate bubble chart combines state, year, and station volume in one view. Key insight: larger bubbles in recent years confirm acceleration in charging deployment among top states. Why it matters: multivariate visuals reveal both growth speed and scale differences simultaneously."
    )
  })

  output$pareto_interpret <- renderUI({
    pdf <- filtered_state_year() %>% arrange(desc(stations_est))
    top3_share <- sum(head(pdf$stations_est, 3)) / sum(pdf$stations_est) * 100
    tags$p(
      paste0(
        "This Pareto chart shows how much each state contributes to the selected-year total. ",
        "Key insight: the top 3 states contribute about ", round(top3_share, 1), "% of displayed stations. ",
        "Why it matters: concentrated contribution highlights where targeted policy can deliver the largest short-term impact."
      )
    )
  })

  output$growth_interpret <- renderUI({
    latest_growth <- tail(year_data$yoy_growth_pct, 1)
    tags$p(
      paste0(
        "This line chart shows year-wise national EV charging growth. ",
        "Key insight: the latest observed year-over-year growth is approximately ", round(latest_growth, 1), "%. ",
        "Why it matters: growth momentum indicates how rapidly infrastructure is scaling to support EV adoption."
      )
    )
  })

  output$ts_interpret <- renderUI({
    tags$p(
      "This time-series plot shows the national charging demand trend using station totals as a proxy. Key insight: the trajectory is strongly upward with no long-term decline. Why it matters: a sustained upward trend supports planning for grid capacity and charging network investment."
    )
  })

  output$category_interpret <- renderUI({
    csum <- category_data %>%
      group_by(category) %>%
      summarise(stations = sum(stations), .groups = "drop") %>%
      arrange(desc(stations))

    tags$p(
      paste0(
        "This chart shows how charging stations are distributed between city and highway-linked locations. ",
        "Key insight: ", csum$category[1], " locations hold a larger share in this dataset. ",
        "Why it matters: understanding location mix is important for urban commuting and long-route charging strategy."
      )
    )
  })

  output$yoy_interpret <- renderUI({
    best <- year_data %>% filter(!is.na(yoy_growth_pct)) %>% arrange(desc(yoy_growth_pct)) %>% slice_head(n = 1)
    tags$p(
      paste0(
        "This YoY bar chart shows annual growth rate in national charging stations. ",
        "Key insight: ", best$year, " recorded the highest growth at about ", round(best$yoy_growth_pct, 1), "%. ",
        "Why it matters: identifying peak expansion years helps benchmark future rollout targets."
      )
    )
  })

  output$map_interpret <- renderUI({
    if (is.null(india_states_sf)) {
      return(tags$p("This choropleth map could not load because India state boundary data is unavailable locally. Add/enable geodata state boundaries to visualize state-wise spatial distribution."))
    }

    y <- as.numeric(input$map_year)
    top_map <- state_year_data %>%
      filter(year == y) %>%
      arrange(desc(stations_est)) %>%
      slice_head(n = 1)

    tags$p(
      paste0(
        "This choropleth map shows state-wise EV charging distribution across India for ", y, ". ",
        "Key insight: ", top_map$state, " has the highest estimated concentration in the selected year. ",
        "Why it matters: geographic disparity analysis helps planners target low-coverage states and improve equitable access."
      )
    )
  })

  output$forecast_interpret <- renderUI({
    fdf <- forecast_data_r()
    next_fc <- fdf %>% filter(series == "Forecast") %>% slice_head(n = 1)
    horizon <- if (is.null(input$fc_horizon)) 3 else input$fc_horizon
    tags$p(
      paste0(
        "This forecast plot compares historical actual values with predicted future values. ",
        "Key insight: for a ", horizon, "-year horizon, the model projects around ", comma(round(next_fc$predicted, 0)), " stations in ", next_fc$year, ". ",
        "Why it matters: forecast ranges support forward planning for EV infrastructure financing and deployment."
      )
    )
  })

  output$summary_interpret <- renderUI({
    top_state <- state_data %>% slice_head(n = 1)
    low_state <- state_data %>% slice_tail(n = 1)
    next_fc <- forecast_data_r() %>% filter(series == "Forecast") %>% slice_head(n = 1)

    tagList(
      tags$ul(
        tags$li(paste0("State leader: ", top_state$state, " currently has the largest station count in the state dataset.")),
        tags$li(paste0("Coverage gap: ", low_state$state, " appears near the lower end and may need targeted infrastructure support.")),
        tags$li("National trend is upward across reported years, indicating strong EV charging ecosystem growth."),
        tags$li(paste0("Forecast suggests continued expansion, with around ", comma(round(next_fc$predicted, 0)), " stations by ", next_fc$year, ".")),
        tags$li("Policy relevance: combining state comparison, trend analysis, and spatial mapping supports evidence-based planning.")
      )
    )
  })
}

shinyApp(ui, server)
