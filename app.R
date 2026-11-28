## ------------------------------------------------------------------------------------
## -------------------------------------- LIBRARIES -----------------------------------
## ------------------------------------------------------------------------------------

library(shiny)
library(bslib)
library(leaflet)
library(sf)
library(tidyverse)
library(stringr)
library(dplyr)
library(readr)
library(readxl)
library(lubridate)
library(viridis)
library(htmlwidgets)
library(ggplot2)
library(tigris)
library(maps)

## ------------------------------------------------------------------------------------
## -------------------------------------- DATA -----------------------------------
## ------------------------------------------------------------------------------------

# US population data from 2010 to 2020 (for rates)
states = read_excel(
  "nst-est2020int-pop.xlsx",
  skip = 4,
  col_names = c("area", "base_2010", paste0("est_", 2010:2019), "census_2020")
) %>% 
  filter(!is.na(base_2010)) %>%                 
  mutate(area = sub("^\\.", "", area)) 

# US population data from 2020 to 2025 
states_2020s = read_excel(
  "NST-EST2025-POP.xlsx",
  skip = 4,
  col_names = c("area", "base_2020", paste0("est_", 2020:2025))
) %>% 
  filter(!is.na(base_2020)) %>%                  
  mutate(area = sub("^\\.", "", area))

states_all = states %>% 
  select(area, base_2010, est_2010:est_2019, census_2020) %>% 
  left_join(states_2020s %>% select(area, base_2020, est_2020:est_2025),
            by = "area")

# Combine the population data with the drug overdose deaths data

pop_long = states_all %>% 
  select(area, starts_with("est_")) %>%
  pivot_longer(-area, names_to = "Year", names_prefix = "est_", values_to = "Population") %>%
  mutate(Year = as.integer(Year))

df = read.csv("C:/Users/Juan Ángel Pérez/Desktop/Drug Map/VSRR_Provisional_Drug_Overdose_Death_Counts.csv") %>%
  filter(Year %in% 2015:2025) %>%
  left_join(pop_long, by = c("State.Name" = "area", "Year" = "Year"))

# Build a tidy table for any indicator (matched by regex on the Indicator column)
prep_indicator = function(pattern) {
  df %>%
    filter(str_detect(Indicator, pattern)) %>%
    transmute(State, State.Name, Year, Month,
              Deaths = Data.Value, Predicted = Predicted.Value, Population) %>%
    mutate(rate_per_100k = Deaths / Population * 100000)
}

# Substance filter: label shown in the app -> regex for the CDC Indicator column
drug_patterns = c(
  "All drug overdose deaths" = "^Number of Drug Overdose Deaths$",
  "Cocaine"                  = "^Cocaine \\(T40\\.5\\)$",
  "Heroin"                   = "^Heroin \\(T40\\.1\\)$",
  "Methadone"                = "^Methadone \\(T40\\.3\\)$",
  "Opioids"                  = "^Opioids \\(T40\\.0-T40\\.4,T40\\.6\\)$"
)

df_drugs = bind_rows(
  lapply(names(drug_patterns), function(nm) {
    prep_indicator(drug_patterns[[nm]]) %>% mutate(Drug = nm)
  })
)

df_us     = df_drugs %>% filter(State == "US")
df_latest = df_drugs %>% filter(State != "US")

# Chart data for the "Reported vs predicted" tab (total deaths only)
make_chart_data = function(d) {
  d %>%
    mutate(
      date  = as.Date(sprintf("%d-%02d-01", Year, match(Month, month.name))),
      place = if_else(State == "US", "United States", State.Name)
    )
}

df_chart = make_chart_data(
  df_drugs %>% filter(Drug == "All drug overdose deaths")
)
place_choices = c("United States",
                  sort(setdiff(unique(df_chart$place), c("United States", NA))))

## ------------------------------------------------------------------------------------
## -------------------------------------- MAP DATA ------------------------------------
## ------------------------------------------------------------------------------------

options(tigris_use_cache = TRUE)

states_sf = tigris::states(cb = TRUE, resolution = "20m") %>%
  select(State = STUSPS, geometry)

## ------------------------------------------------------------------------------------
## -------------------------------------- HELPERS -------------------------------------
## ------------------------------------------------------------------------------------

# Collapsible section for the floating panel
section = function(id, title, ..., open = TRUE) {
  tagList(
    tags$button(
      class = paste("sec-head", if (!open) "collapsed"),
      type = "button",
      `data-bs-toggle` = "collapse",
      `data-bs-target` = paste0("#", id),
      `aria-expanded`  = tolower(open),
      title
    ),
    div(id = id, class = paste("collapse", if (open) "show"),
        div(class = "sec-body", ...))
  )
}

# Wrapper that gives non-map tabs some padding while still filling the page
padded = function(...) {
  div(class = "html-fill-container html-fill-item p-3", ...)
}

# Draw the state polygons + legend on a leaflet proxy
draw_states = function(proxy, d, metric, period_label, unit_label = "Deaths") {

  metric_label = if (metric == "Deaths") unit_label else paste(unit_label, "per 100k")
  pal = colorNumeric("YlOrRd", domain = d$value, na.color = "#9e9e9e")
  fmt = if (metric == "Deaths") scales::comma else function(x) round(x, 1)

  labels = sprintf(
    "<strong>%s</strong><br/>%s: %s",
    d$State, metric_label,
    ifelse(is.na(d$value), "No data", fmt(d$value))
  ) %>% lapply(htmltools::HTML)

  proxy = proxy %>%
    clearShapes() %>%
    clearControls() %>%
    addPolygons(
      data = d,
      fillColor = ~pal(value),
      fillOpacity = 0.7,
      color = "white", weight = 1,
      label = labels,
      highlightOptions = highlightOptions(weight = 2, color = "#333",
                                          bringToFront = TRUE)
    ) %>%
    # Main legend: only the non-missing values, so no "No data" row inside it
    addLegend(
      data = d,
      pal = pal, values = ~value[!is.na(value)],
      title = paste0(metric_label, "<br><small>", period_label, "</small>"),
      position = "bottomleft"
    )

  # Separate "No data" legend, only when some states have no data
  if (any(is.na(d$value))) {
    proxy = proxy %>%
      addLegend(
        colors   = "#9e9e9e",
        labels   = "No data (suppressed or unavailable)",
        opacity  = 0.7,
        position = "bottomleft",
        className = "info legend nodata-legend"
      )
  }

  proxy
}

# When the year (or substance) changes, only offer months that have data
update_months = function(session, data, year, current_month, input_id = "month") {
  available = data %>%
    filter(Year == as.integer(year), !is.na(Deaths)) %>%
    pull(Month) %>%
    unique()
  available = month.name[month.name %in% available]

  updateSelectInput(
    session, input_id,
    choices  = available,
    selected = if (!is.null(current_month) && current_month %in% available)
      current_month else tail(available, 1)
  )
}

# Shared ggplot look
base_theme = theme_minimal(base_size = 14) +
  theme(
    legend.position    = "top",
    legend.title       = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#e5e7eb"),
    axis.line.x        = element_line(color = "#cbd5e1")
  )

## ------------------------------------------------------------------------------------
## -------------------------------------- UI ------------------------------------------
## ------------------------------------------------------------------------------------

app_theme = bs_theme(
  version    = 5,
  bootswatch = "flatly",
  primary    = "#b23a48",
  base_font  = font_google("Inter")
) %>%
  bs_add_rules("
    body { background: #eef2f7; }
    .card { border: 0; border-radius: 12px;
            box-shadow: 0 2px 10px rgba(31, 42, 68, .10); }
    .chart-title { font-size: 1.15rem; font-weight: 600; color: #1f2a44; }
    .note { font-size: .72rem; color: #6b7280; margin: 4px 0 0; }
    .shiny-input-container { margin-bottom: 8px; }

    /* Map tab: container for the map + floating panel */
    .map-wrap { position: relative; }

    /* Floating panel */
    .panel-float {
      background: rgba(255, 255, 255, .92);
      backdrop-filter: blur(4px);
      border-radius: 12px;
      box-shadow: 0 4px 18px rgba(31, 42, 68, .25);
      padding: 6px 14px 10px;
      z-index: 1000;
      max-height: calc(100vh - 140px);
      overflow-y: auto;
    }
    .panel-title { font-size: 1.15rem; font-weight: 600; color: #1f2a44;
                   margin: 8px 0 4px; }

    /* Collapsible section headers */
    .sec-head {
      width: 100%; text-align: left; background: none; border: 0;
      border-top: 1px solid #e5e7eb; padding: 9px 0 7px;
      font-weight: 600; font-size: .9rem; color: #1f2a44;
      display: flex; justify-content: space-between; align-items: center;
    }
    .sec-head::after { content: '\\25BE'; transition: transform .2s; }
    .sec-head.collapsed::after { transform: rotate(-90deg); }
    .sec-body { padding-bottom: 6px; }

    /* Mini summary stats */
    .stat-row { display: flex; gap: 8px; margin: 2px 0 10px; }
    .stat { flex: 1; background: #fff; border-left: 4px solid #b23a48;
            border-radius: 8px; padding: 6px 8px;
            box-shadow: 0 1px 4px rgba(31, 42, 68, .08); }
    .stat .lbl { font-size: .68rem; color: #6b7280; line-height: 1.1; }
    .stat .val { font-size: 1.15rem; font-weight: 600; color: #1f2a44; }

    /* Button that toggles the whole floating panel */
    .panel-toggle {
      display: block; margin: 0 0 8px auto;
      background: #ffffff; color: #1f2a44; font-weight: 600; font-size: .85rem;
      border: 0; border-radius: 999px; padding: 7px 14px;
      box-shadow: 0 2px 10px rgba(31, 42, 68, .25);
    }
    .panel-toggle:hover { background: #f3f4f6; }

    /* 'No data' legend */
    .nodata-legend { font-weight: 600; color: #1f2a44; font-size: .85rem;
                     padding: 6px 10px; margin-top: 6px; }
    .nodata-legend i { border: 1px solid #6b7280; }
    

    
  ")

# --- Tab 1: map of deaths, with substance filter
tab_map = nav_panel(
  "Deaths map",
  div(
    class = "map-wrap html-fill-container html-fill-item",

    leafletOutput("map", width = "100%", height = "100%"),

    absolutePanel(
      top = 15, right = 15, width = 340, style = "z-index: 1000;",

      tags$button(
        class = "panel-toggle", type = "button",
        `data-bs-toggle` = "collapse",
        `data-bs-target` = "#panel_body",
        `aria-expanded`  = "true",
        "\u2630  Show / hide panel"
      ),

      div(
        id = "panel_body", class = "collapse show panel-float",

        div(class = "panel-title", textOutput("panel_title", inline = TRUE)),

        section("sec_stats", "Statistics",
          div(class = "stat-row",
            div(class = "stat", div(class = "lbl", "US deaths"),
                div(class = "val", textOutput("us_total", inline = TRUE))),
            div(class = "stat", div(class = "lbl", "Per 100k"),
                div(class = "val", textOutput("us_rate", inline = TRUE))),
            div(class = "stat", div(class = "lbl", "vs. year before"),
                div(class = "val", textOutput("us_yoy", inline = TRUE)))
          )
        ),

        section("sec_period", "Filters",
          selectInput("drug", "Substance",
                      choices = names(drug_patterns),
                      selected = "All drug overdose deaths"),
          radioButtons("metric", "Color by",
                       choices = c("Number of deaths" = "Deaths",
                                   "Deaths per 100k"  = "rate_per_100k")),
          selectInput("year", "Period ending in: year",
                      choices = sort(unique(df_latest$Year)),
                      selected = max(df_latest$Year)),
          selectInput("month", "Period ending in: month",
                      choices = month.name, selected = "December"),
          p(class = "note",
            "Source: CDC VSRR. Each value covers the 12 months ending in the selected month. ",
            "Rates use the population of the selected calendar year. ",
            "States with suppressed counts show as 'No data'.")
        )
      )
    )
  )
)

# --- Tab 2: reported vs predicted graph
tab_graph = nav_panel(
  "Reported vs. predicted",
  padded(
    card(
      full_screen = TRUE,
      card_header(
        div(class = "d-flex justify-content-between align-items-center flex-wrap gap-3",
          div(class = "chart-title", "Reported vs. predicted drug overdose deaths"),
          div(class = "d-flex align-items-center gap-3",
            radioButtons("type", NULL,
                         choices = c("Line" = "line", "Bars" = "bars"),
                         selected = "line", inline = TRUE),
            div(style = "width: 220px;",
                selectInput("place", NULL, choices = place_choices,
                            selected = "United States", width = "100%"))
          )
        )
      ),
      plotOutput("pred_plot", height = "100%"),
      card_footer(
        class = "note",
        "Source: CDC VSRR Provisional Drug Overdose Death Counts. ",
        "Each point is a 12-month-ending total. Predicted values adjust for ",
        "reporting delays, so the lines differ mostly in the latest months."
      )
    )
  )
)

ui = page_navbar(
  title    = "US Drug Overdose Deaths",
  theme    = app_theme,
  fillable = TRUE,
  padding  = 0,
  tab_map,
  tab_graph
)

## ------------------------------------------------------------------------------------
## -------------------------------------- SERVER --------------------------------------
## ------------------------------------------------------------------------------------

server = function(input, output, session) {

  ## ---------------- Tab 1: map ----------------

  output$panel_title = renderText({
    req(input$drug)
    if (input$drug == "All drug overdose deaths") "US Drug Overdose Deaths"
    else paste("US", input$drug, "Overdose Deaths")
  })

  # Months offered depend on the year and on the selected substance
  observeEvent(list(input$year, input$drug), {
    req(input$year, input$drug)
    update_months(session,
                  df_latest %>% filter(Drug == input$drug),
                  input$year, input$month)
  })

  map_data = reactive({
    req(input$year, input$month, input$drug)
    period = df_latest %>%
      filter(Drug == input$drug,
             Year == as.integer(input$year), Month == input$month)
    states_sf %>%
      left_join(period, by = "State") %>%
      mutate(value = .data[[input$metric]])
  })

  output$map = renderLeaflet({
    leaflet(options = leafletOptions(minZoom = 3)) %>%
      addTiles() %>%
      setView(lng = -96, lat = 38, zoom = 4)
  })

  observe({
    d = map_data()
    req(any(!is.na(d$value)))
    leafletProxy("map") %>%
      draw_states(d, input$metric,
                  paste0(input$drug, "<br>12 months ending ",
                         input$month, " ", input$year))
  })

  us_now = reactive({
    req(input$year, input$month, input$drug)
    df_us %>% filter(Drug == input$drug,
                     Year == as.integer(input$year), Month == input$month)
  })

  us_prev = reactive({
    req(input$year, input$month, input$drug)
    df_us %>% filter(Drug == input$drug,
                     Year == as.integer(input$year) - 1, Month == input$month)
  })

  output$us_total = renderText({
    r = us_now()
    if (nrow(r) == 0 || is.na(r$Deaths)) "No data" else scales::comma(r$Deaths)
  })

  output$us_rate = renderText({
    r = us_now()
    if (nrow(r) == 0 || is.na(r$rate_per_100k)) "No data" else round(r$rate_per_100k, 1)
  })

  output$us_yoy = renderText({
    now = us_now(); prev = us_prev()
    if (nrow(now) == 0 || nrow(prev) == 0 || is.na(now$Deaths) || is.na(prev$Deaths)) {
      "n/a"
    } else {
      sprintf("%+.1f%%", (now$Deaths / prev$Deaths - 1) * 100)
    }
  })

  ## ---------------- Tab 2: graph ----------------

  output$pred_plot = renderPlot({
    req(input$place, input$type)

    d_place = df_chart %>% filter(place == input$place)

    if (input$type == "line") {

      d = d_place %>%
        arrange(date) %>%
        select(date, Reported = Deaths, Predicted) %>%
        pivot_longer(-date, names_to = "series", values_to = "value")

      ggplot(d, aes(date, value, color = series, linetype = series)) +
        geom_line(linewidth = 1.1, na.rm = TRUE) +
        scale_color_manual(values = c(Reported = "#e8452c", Predicted = "#1f2a44")) +
        scale_linetype_manual(values = c(Reported = "solid", Predicted = "dashed")) +
        scale_y_continuous(labels = scales::comma) +
        scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
        expand_limits(y = 0) +
        labs(x = NULL, y = NULL) +
        base_theme

    } else {

      # One bar per year: the December 12-month-ending total
      d_dec = d_place %>%
        filter(Month == "December") %>%
        arrange(Year) %>%
        select(Year, Reported = Deaths, Predicted)

      ggplot(d_dec, aes(Year)) +
        geom_col(aes(y = Reported, fill = "Reported"),
                 width = 0.7, na.rm = TRUE) +
        geom_point(aes(y = Predicted, color = "Predicted"),
                   size = 3, na.rm = TRUE) +
        scale_fill_manual(values  = c(Reported  = "#e8452c")) +
        scale_color_manual(values = c(Predicted = "#1f2a44")) +
        scale_y_continuous(labels = scales::comma) +
        scale_x_continuous(breaks = scales::breaks_width(1)) +
        expand_limits(y = 0) +
        labs(x = NULL, y = NULL) +
        base_theme
    }
  }, res = 96)
}

shinyApp(ui, server)