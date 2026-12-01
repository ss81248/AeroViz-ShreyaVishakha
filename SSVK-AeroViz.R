# ================================================================
# AeroViz 3.3 | U.S. Flight Delays and Airport Connectivity
# Data Visualization Class Project
# Shreya Srikanth and Vishakha Nikam
# ================================================================

# 1. PACKAGES -----------------------------------------------------
packages <- c("shiny", "bslib", "dplyr", "tidyr", "readr", "ggplot2",
              "plotly", "leaflet", "DT", "scales")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) install.packages(missing_packages, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(dplyr); library(tidyr)
  library(readr); library(ggplot2); library(plotly); library(leaflet)
  library(DT); library(scales)
})

# 2. DATA FILES ---------------------------------------------------
# Use local files while developing. For online publishing, place both
# CSV files in the app folder and change these paths to their filenames.
delay_path <- "~/Downloads/Airline_Delay_Cause (1).csv"
route_path <- "~/Downloads/flight_data_2024 (2).csv"
if (!file.exists(delay_path)) stop("Delay CSV not found: ", delay_path)
if (!file.exists(route_path)) stop("Route CSV not found: ", route_path)

# Cache cleaned data to make repeat launches faster.
cache_dir <- file.path(dirname(path.expand(delay_path)), "AeroViz_Cache")
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
cache_path <- file.path(cache_dir, "aeroviz3_data.rds")
cache_ok <- file.exists(cache_path) &&
  file.info(cache_path)$mtime >= max(file.info(c(delay_path, route_path))$mtime)

if (cache_ok) {
  prepared <- readRDS(cache_path)
} else {
  raw <- read_csv(delay_path, show_col_types = FALSE)
  required <- c("year", "month", "airport", "carrier_name", "arr_flights",
                "arr_del15", "arr_delay", "carrier_delay", "weather_delay",
                "nas_delay", "security_delay", "late_aircraft_delay")
  missing_cols <- setdiff(required, names(raw))
  if (length(missing_cols)) stop("Missing delay columns: ", paste(missing_cols, collapse = ", "))
  delays <- raw %>%
    filter(if_all(all_of(required), ~ !is.na(.x))) %>%
    filter(year %in% 2022:2024, month %in% 1:12, arr_flights > 0) %>%
    mutate(year = as.integer(year), month = as.integer(month),
           airport = as.character(airport), carrier_name = as.character(carrier_name))
  rm(raw)
  routes <- read_csv(route_path,
                     col_select = all_of(c("year", "month", "origin", "dest")),
                     show_col_types = FALSE) %>%
    filter(year == 2024, month == 1, !is.na(origin), !is.na(dest),
           origin != "", dest != "", origin != dest) %>%
    distinct(origin, dest)
  connectivity <- routes %>% count(origin, name = "destinations") %>% rename(airport = origin)
  january <- delays %>% filter(year == 2024, month == 1) %>%
    group_by(airport) %>%
    summarise(flights = sum(arr_flights), delayed = sum(arr_del15), .groups = "drop") %>%
    filter(flights > 0) %>%
    mutate(delay_rate = 100 * delayed / flights) %>%
    inner_join(connectivity, by = "airport")
  prepared <- list(delays = delays, routes = routes,
                   connectivity = connectivity, january = january)
  saveRDS(prepared, cache_path)
}
delay_data <- prepared$delays
route_data <- prepared$routes
connectivity_data <- prepared$connectivity
january_data <- prepared$january
rm(prepared)

# 3. AIRPORT COORDINATES ------------------------------------------
# The airport reference stores coordinates as "longitude, latitude".
# An earlier version accidentally reversed these values, causing an
# empty map. These built-in locations also keep major airports visible
# if the optional reference download is unavailable.

airport_locations <- c(
  "ATL,33.6407,-84.4277", "ORD,41.9742,-87.9073", "DFW,32.8998,-97.0403",
  "DEN,39.8561,-104.6737", "LAX,33.9416,-118.4085", "JFK,40.6413,-73.7781",
  "LGA,40.7769,-73.8740", "EWR,40.6895,-74.1745", "SFO,37.6213,-122.3790",
  "SEA,47.4502,-122.3088", "LAS,36.0840,-115.1537", "MCO,28.4312,-81.3081",
  "MIA,25.7954,-80.2901", "CLT,35.2144,-80.9473", "PHX,33.4342,-112.0116",
  "IAH,29.9902,-95.3368", "HOU,29.6454,-95.2789", "BOS,42.3656,-71.0096",
  "MSP,44.8848,-93.2223", "DTW,42.2162,-83.3554", "PHL,39.8744,-75.2424",
  "BWI,39.1754,-76.6684", "DCA,38.8512,-77.0402", "IAD,38.9531,-77.4565",
  "SLC,40.7899,-111.9791", "SAN,32.7338,-117.1933", "PDX,45.5898,-122.5951",
  "TPA,27.9755,-82.5332", "FLL,26.0726,-80.1527", "BNA,36.1263,-86.6774",
  "AUS,30.1975,-97.6664", "DAL,32.8471,-96.8518", "STL,38.7487,-90.3700",
  "MCI,39.2976,-94.7139", "RDU,35.8776,-78.7875", "SJC,37.3639,-121.9289",
  "OAK,37.7126,-122.2197", "SMF,38.6954,-121.5908", "SNA,33.6757,-117.8682",
  "ONT,34.0560,-117.6012", "BUR,34.2007,-118.3587", "SAT,29.5337,-98.4698",
  "MSY,29.9934,-90.2580", "IND,39.7173,-86.2944", "CMH,39.9980,-82.8919",
  "CLE,41.4117,-81.8498", "PIT,40.4915,-80.2329", "CVG,39.0488,-84.6678",
  "SDF,38.1744,-85.7360", "MEM,35.0424,-89.9767", "JAX,30.4941,-81.6879",
  "RSW,26.5362,-81.7552", "PBI,26.6832,-80.0956", "MKE,42.9472,-87.8966",
  "MDW,41.7868,-87.7522", "OMA,41.3032,-95.8941", "OKC,35.3931,-97.6007",
  "TUL,36.1984,-95.8881", "ABQ,35.0402,-106.6090", "ELP,31.8072,-106.3778",
  "BOI,43.5644,-116.2228", "GEG,47.6199,-117.5338", "RNO,39.4991,-119.7681",
  "TUS,32.1161,-110.9410", "COS,38.8058,-104.7008", "DSM,41.5340,-93.6631",
  "RIC,37.5052,-77.3197", "ORF,36.8946,-76.2012", "CHS,32.8986,-80.0405",
  "SAV,32.1276,-81.2021", "GSP,34.8957,-82.2189", "BHM,33.5629,-86.7535",
  "HSV,34.6372,-86.7751", "PNS,30.4734,-87.1866", "MOB,30.6912,-88.2428",
  "JAN,32.3112,-90.0759", "LIT,34.7294,-92.2243", "XNA,36.2819,-94.3068",
  "TYS,35.8110,-83.9940", "BTR,30.5332,-91.1496", "BUF,42.9405,-78.7322",
  "ROC,43.1189,-77.6724", "SYR,43.1112,-76.1063", "ALB,42.7483,-73.8017",
  "BDL,41.9389,-72.6832", "PVD,41.7240,-71.4282", "PWM,43.6462,-70.3093",
  "GRR,42.8808,-85.5228", "FNT,42.9654,-83.7436", "DAY,39.9024,-84.2194",
  "CAK,40.9161,-81.4422", "FAT,36.7762,-119.7181", "PSP,33.8297,-116.5067",
  "EUG,44.1246,-123.2119", "MFR,42.3742,-122.8735", "BZN,45.7775,-111.1530",
  "MSO,46.9163,-114.0906", "BIL,45.8077,-108.5429", "FAR,46.9207,-96.8158",
  "FSD,43.5820,-96.7419", "RAP,44.0453,-103.0574", "GJT,39.1224,-108.5267"
)

built_in_coordinates <- read.csv(
  text = paste(c("airport,latitude,longitude", airport_locations), collapse = "\n"),
  stringsAsFactors = FALSE
)

coordinate_path <- file.path(cache_dir, "airport-codes.csv")
if (!file.exists(coordinate_path)) {
  tryCatch(
    download.file(
      "https://raw.githubusercontent.com/datasets/airport-codes/master/data/airport-codes.csv",
      coordinate_path, mode = "wb", quiet = TRUE
    ),
    error = function(e) message("Using built-in airport locations: ", e$message)
  )
}

coordinates <- built_in_coordinates
if (file.exists(coordinate_path)) {
  reference <- tryCatch(
    read_csv(coordinate_path, show_col_types = FALSE),
    error = function(e) NULL
  )
  if (!is.null(reference) &&
      all(c("iso_country", "iata_code", "coordinates") %in% names(reference))) {
    downloaded_coordinates <- reference %>%
      filter(iso_country == "US", !is.na(iata_code), !is.na(coordinates)) %>%
      mutate(
        longitude = suppressWarnings(as.numeric(sub(",.*$", "", coordinates))),
        latitude = suppressWarnings(as.numeric(sub("^.*?,", "", coordinates)))
      ) %>%
      filter(is.finite(latitude), is.finite(longitude),
             between(latitude, 24, 50), between(longitude, -125, -66)) %>%
      distinct(iata_code, .keep_all = TRUE) %>%
      transmute(airport = iata_code, latitude, longitude)
    
    # Keep the local coordinates for known airports and add any
    # additional airports from the downloaded reference.
    coordinates <- bind_rows(
      built_in_coordinates,
      downloaded_coordinates %>%
        filter(!airport %in% built_in_coordinates$airport)
    )
  }
}

# Clean airport codes before matching to coordinates.
coordinates <- coordinates %>%
  mutate(airport = toupper(trimws(airport))) %>%
  distinct(airport, .keep_all = TRUE)
delay_data <- delay_data %>% mutate(airport = toupper(trimws(airport)))
route_data <- route_data %>% mutate(origin = toupper(trimws(origin)),
                                    dest = toupper(trimws(dest)))
connectivity_data <- connectivity_data %>% mutate(airport = toupper(trimws(airport)))
january_data <- january_data %>% mutate(airport = toupper(trimws(airport)))

# Airport names used to make chart labels easier to understand.
# Codes without a known name are shown as their three-letter code.
airport_names <- c(
  ATL="Atlanta Hartsfield-Jackson", ORD="Chicago O'Hare",
  DEN="Denver International", DFW="Dallas/Fort Worth",
  CLT="Charlotte Douglas", LAX="Los Angeles International",
  LAS="Las Vegas Harry Reid", SEA="Seattle-Tacoma",
  PHX="Phoenix Sky Harbor", MCO="Orlando International",
  MIA="Miami International", JFK="New York JFK",
  LGA="New York LaGuardia", EWR="Newark Liberty",
  BOS="Boston Logan", SFO="San Francisco International",
  IAH="Houston Bush", HOU="Houston Hobby",
  MSP="Minneapolis-St. Paul", DTW="Detroit Metropolitan",
  PHL="Philadelphia International", BWI="Baltimore/Washington",
  DCA="Washington Reagan", IAD="Washington Dulles",
  SLC="Salt Lake City", SAN="San Diego International",
  PDX="Portland International", TPA="Tampa International",
  FLL="Fort Lauderdale", BNA="Nashville International",
  AUS="Austin-Bergstrom", DAL="Dallas Love Field",
  STL="St. Louis Lambert", MCI="Kansas City International",
  RDU="Raleigh-Durham", SJC="San Jose Mineta",
  OAK="Oakland International", SMF="Sacramento International",
  SNA="Orange County John Wayne", ONT="Ontario International",
  BUR="Hollywood Burbank", SAT="San Antonio International",
  MSY="New Orleans Armstrong", IND="Indianapolis International",
  CMH="Columbus John Glenn", CLE="Cleveland Hopkins",
  PIT="Pittsburgh International", CVG="Cincinnati/Northern Kentucky",
  SDF="Louisville Muhammad Ali", MEM="Memphis International",
  JAX="Jacksonville International", RSW="Southwest Florida",
  PBI="Palm Beach International", MKE="Milwaukee Mitchell",
  MDW="Chicago Midway", OMA="Omaha Eppley",
  OKC="Oklahoma City Will Rogers", TUL="Tulsa International",
  ABQ="Albuquerque Sunport", ELP="El Paso International",
  BOI="Boise Airport", GEG="Spokane International",
  RNO="Reno-Tahoe", TUS="Tucson International",
  COS="Colorado Springs", DSM="Des Moines International",
  RIC="Richmond International", ORF="Norfolk International",
  CHS="Charleston International", SAV="Savannah/Hilton Head",
  GSP="Greenville-Spartanburg", BHM="Birmingham-Shuttlesworth",
  HSV="Huntsville International", PNS="Pensacola International",
  MOB="Mobile Regional", JAN="Jackson-Medgar Wiley Evers",
  LIT="Little Rock Clinton", XNA="Northwest Arkansas",
  TYS="Knoxville McGhee Tyson", BTR="Baton Rouge Metropolitan",
  BUF="Buffalo Niagara", ROC="Rochester Frederick Douglass",
  SYR="Syracuse Hancock", ALB="Albany International",
  BDL="Hartford Bradley", PVD="Rhode Island T. F. Green",
  PWM="Portland Maine", GRR="Grand Rapids Ford",
  FNT="Flint Bishop", DAY="Dayton International",
  CAK="Akron-Canton", FAT="Fresno Yosemite",
  PSP="Palm Springs", EUG="Eugene Airport",
  MFR="Medford Rogue Valley", BZN="Bozeman Yellowstone",
  MSO="Missoula Montana", BIL="Billings Logan",
  FAR="Fargo Hector", FSD="Sioux Falls",
  RAP="Rapid City Regional", GJT="Grand Junction Regional"
)

airport_label <- function(code) {
  code <- as.character(code)
  full_name <- unname(airport_names[code])
  ifelse(is.na(full_name), code, paste0(full_name, " (", code, ")"))
}

# Google Maps search URLs open public listings and their Reviews tab.
# They do not fetch or copy reviews into AeroViz.
google_review_url <- function(code) {
  label <- airport_label(code)
  paste0(
    "https://www.google.com/maps/search/?api=1&query=",
    utils::URLencode(paste(label, "airport reviews"), reserved = TRUE)
  )
}

# 4. REUSABLE CALCULATIONS ----------------------------------------
rate_of <- function(data) {
  total <- sum(data$arr_flights, na.rm = TRUE)
  if (!is.finite(total) || total <= 0) return(NA_real_)
  100 * sum(data$arr_del15, na.rm = TRUE) / total
}
percent_text <- function(x) if (length(x) == 0 || !is.finite(x)) "N/A" else sprintf("%.2f%%", x)
number_text <- function(x) scales::comma(x, accuracy = 1)
empty_plot <- function(message = "No data for the selected filters") {
  plot_ly() %>% layout(
    annotations = list(list(text = message, x = 0.5, y = 0.5,
                            xref = "paper", yref = "paper", showarrow = FALSE)),
    xaxis = list(visible = FALSE), yaxis = list(visible = FALSE))
}
metric_names <- c("Delay rate (%)" = "rate", "Arriving flights" = "flights",
                  "Delayed flights" = "delayed", "Delay minutes" = "minutes")
cause_names <- c("Carrier" = "carrier_delay", "Weather" = "weather_delay",
                 "Airspace / NAS" = "nas_delay", "Security" = "security_delay",
                 "Late aircraft" = "late_aircraft_delay")

# 5. VISUAL DESIGN ------------------------------------------------
css <- "
/* Larger navigation icon, clearer slider numbers, and readable tables */
.plane-logo { font-size:30px; line-height:1; vertical-align:middle; margin-right:5px; }
.irs-grid-text, .irs-min, .irs-max, .irs-single, .irs-from, .irs-to {
  font-size:13px !important;
}
.irs-grid-text { color:#24465a !important; }
.irs-grid { margin-top:3px; }
.dataTables_wrapper th { font-weight:700; white-space:nowrap; }
.table-guide { color:#587080; font-size:13px; margin:8px 0 13px; }
body { background:#f2f6f9; color:#19384b; font-family:Arial,sans-serif; }
.navbar { background:#102e42 !important; }
.navbar-brand,.navbar .nav-link { color:white !important; }
.navbar .nav-link.active { color:#8be3d9 !important; font-weight:700; }
.hero { background:linear-gradient(115deg,#102e42,#176c7b); color:white;
        border-radius:15px; padding:23px 27px; margin:15px 0; }
.hero h2 { font-size:26px; font-weight:700; margin-bottom:7px; }
.hero p { margin-bottom:0; color:#d9eef1; }
.filter-box { background:#e5eff3; border-radius:13px; padding:16px 18px; margin-bottom:14px; }
.chart-card { background:white; border:1px solid #dbe7ec; border-radius:13px;
              padding:16px; margin-bottom:16px; min-width:0; width:100%;
              overflow:hidden; position:relative; box-sizing:border-box; }
.chart-card .html-widget, .chart-card .shiny-plot-output { max-width:100%; }
.bslib-grid { align-items:start; }
.bslib-grid > * { min-width:0; }
.chart-card h4 { font-size:16px; font-weight:700; margin-bottom:9px; color:#173d52; }
.metric-card { background:white; border-left:4px solid #1599a3; border-radius:11px;
               padding:13px 16px; margin-bottom:12px; }
.metric-card small { color:#607d8c; display:block; font-size:12px; }
.metric-card .shiny-text-output { font-size:24px; font-weight:700; }
.selection-bar { background:#e6f5f3; padding:11px 15px; border-radius:9px;
                 margin-bottom:13px; border-left:4px solid #1599a3; }
.research-note { background:#edf7f6; border-left:4px solid #169aa0;
                 border-radius:9px; padding:15px; margin:12px 0; }
.research-note p { margin-bottom:7px; }
@media(max-width:800px) { .hero h2 {font-size:21px;} }
"
chart_card <- function(title, ...) div(class = "chart-card", h4(title), ...)
metric_card <- function(label, id) div(class = "metric-card", tags$small(label), textOutput(id))

# 6. DASHBOARD INTERFACE ------------------------------------------
ui <- page_navbar(
  title = tags$span(tags$span("✈", class = "plane-logo"), " AeroViz | Flight Intelligence"),
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#168e9b"),
  header = tags$head(tags$style(HTML(css))),
  
  nav_panel("Exploration Studio",
            div(class = "hero", h2("U.S. Flight Delay Explorer"),
                p("Explore how airport delays vary across years, months, airlines, and locations.")),
            div(class = "filter-box",
                h4("Choose what to explore"),
                layout_columns(fill = FALSE, 
                               selectInput("year", "Year", choices = c("All years" = "all", "2022", "2023", "2024"), selected = "all"),
                               selectInput("month", "Month", choices = c("All months" = "all", setNames(as.character(1:12), month.name)), selected = "all"),
                               selectInput("airline", "Airline", choices = c("All airlines" = "all", sort(unique(delay_data$carrier_name))), selected = "all"),
                               selectInput("airport", "Airport focus", choices = c("All airports" = "all", sort(unique(delay_data$airport))), selected = "all"),
                               col_widths = c(3, 3, 3, 3)
                ),
                layout_columns(fill = FALSE, 
                               selectInput("map_metric", "Map and ranking measure", choices = metric_names, selected = "rate"),
                               selectInput("cause", "Highlight delay cause", choices = c("All causes" = "all", names(cause_names)), selected = "all"),
                               sliderInput("minimum_flights", "Minimum Arriving Flights per Airport", min = 0, max = 50000, value = 0, step = 500, width = "100%"),
                               div(style = "padding-top:25px;", actionButton("reset", "Reset all filters", class = "btn-outline-secondary")),
                               col_widths = c(3, 3, 4, 2)
                )
            ),
            div(class = "selection-bar", strong("Current view: "), textOutput("current_view", inline = TRUE)),
            layout_columns(fill = FALSE, metric_card("Arriving flights", "total_flights"),
                           metric_card("Delayed flights", "total_delayed"),
                           metric_card("Delay rate", "overall_rate"),
                           metric_card("Airports represented", "total_airports"),
                           col_widths = c(3, 3, 3, 3)),
            layout_columns(fill = FALSE, 
                           chart_card("U.S. airport map", p("Click a marker to focus on an airport."),
                                      leafletOutput("airport_map", height = "310px")),
                           chart_card("Top Airports by Selected Measure", plotlyOutput("airport_ranking", height = "380px")),
                           col_widths = c(7, 5)
            ),
            layout_columns(fill = FALSE, 
                           chart_card("Monthly delay trend", plotlyOutput("monthly_trend", height = "300px")),
                           chart_card("Delay causes (minutes)", plotlyOutput("delay_causes", height = "300px")),
                           col_widths = c(7, 5)
            ),
            layout_columns(fill = FALSE, 
                           chart_card("Seasonal delay heatmap", plotlyOutput("seasonal_heatmap", height = "310px")),
                           chart_card("Airline performance", plotlyOutput("airline_chart", height = "310px")),
                           col_widths = c(6, 6)
            ),
            chart_card("Airport Summary Table",
                       p(class = "table-guide",
                         "Airport = three-letter airport code; Arriving Flights = total reported arrivals; ",
                         "Delayed Flights = arrivals delayed at least 15 minutes; ",
                         "Delay Minutes = total reported arrival-delay minutes; ",
                         "Delay Rate (%) = delayed flights divided by arriving flights × 100."),
                       DTOutput("airport_table")),
            downloadButton("download_data", "Download filtered delay data")
  ),
  
  nav_panel("Airport Comparison",
            div(class = "hero", h2("Airport Comparison Lab"),
                p("Compare two airports during the selected year and month.")),
            div(class = "selection-bar", strong("Comparison period: "), textOutput("comparison_period", inline = TRUE),
                p("This comparison includes all airlines to keep the airport comparison consistent.")),
            layout_columns(fill = FALSE, 
                           selectInput("airport_a", "Airport A", choices = sort(unique(delay_data$airport)),
                                       selected = if ("ATL" %in% delay_data$airport) "ATL" else sort(unique(delay_data$airport))[1]),
                           selectInput("airport_b", "Airport B", choices = sort(unique(delay_data$airport)),
                                       selected = if ("ORD" %in% delay_data$airport) "ORD" else tail(sort(unique(delay_data$airport)), 1)),
                           col_widths = c(6, 6)
            ),
            layout_columns(fill = FALSE, 
                           chart_card("Delay rate comparison", plotlyOutput("comparison_bar", height = "340px")),
                           chart_card("Monthly delay trends", plotlyOutput("comparison_trend", height = "340px")),
                           col_widths = c(5, 7)
            ),
            chart_card("Comparison Statistics",
                       p(class = "table-guide", "Delay Rate (%) is the share of arriving flights delayed at least 15 minutes."),
                       DTOutput("comparison_table")),
            chart_card("Public Flyer Reviews — Google Maps",
                       p(class = "table-guide",
                         "Read public Google Maps reviews for the two selected airports. ",
                         "These reviews are external opinions, not part of the flight-delay dataset. ",
                         "They are not used in the statistical analysis."),
                       layout_columns(fill = FALSE,
                                      div(
                                        h5(textOutput("review_name_a", inline = TRUE)),
                                        uiOutput("review_link_a")
                                      ),
                                      div(
                                        h5(textOutput("review_name_b", inline = TRUE)),
                                        uiOutput("review_link_b")
                                      ),
                                      col_widths = c(6, 6)
                       ),
                       p(class = "table-guide",
                         "Google Maps opens in a new browser tab. Select the Reviews section ",
                         "on the airport listing to read individual traveler experiences.")
            )
  ),
  
  nav_panel("Connectivity Lab",
            div(class = "hero", h2("Connectivity and Real-World Decisions"),
                p("Understand what January 2024 airport connectivity and delay patterns may mean for travelers and planners.")),
            div(class = "research-note",
                strong("Important: January 2024 only"),
                p("Connectivity is the number of distinct destinations observed in the route sample. The correlation uses January 2024 delays, not the full three-year period. This is a sample-based measure, not a complete national route network.")),
            layout_columns(fill = FALSE, metric_card("Matched airports", "matched_airports"),
                           metric_card("Pearson correlation (r)", "correlation"),
                           metric_card("Observed origin–destination pairs", "route_count"),
                           col_widths = c(4, 4, 4)),
            div(class = "research-note", h4("What does this correlation mean?"),
                textOutput("correlation_explanation"),
                p("Correlation describes association, not causation. Other factors—weather, traffic, airline operations, and hub schedules—can influence delays.")),
            layout_columns(fill = FALSE, 
                           chart_card("Connectivity vs. delay exposure", p("Click a dot to investigate an airport."),
                                      plotlyOutput("connectivity_scatter", height = "365px")),
                           chart_card("Most connected airports in the sample", plotlyOutput("connectivity_ranking", height = "390px")),
                           col_widths = c(7, 5)
            ),
            layout_columns(fill = FALSE, 
                           selectInput("hub", "Investigate an airport", choices = sort(unique(route_data$origin)),
                                       selected = if ("ATL" %in% route_data$origin) "ATL" else sort(unique(route_data$origin))[1]),
                           div(class = "research-note", h4("Airport interpretation"), uiOutput("airport_interpretation")),
                           col_widths = c(4, 8)
            ),
            chart_card("Observed routes from selected airport", leafletOutput("network_map", height = "340px")),
            chart_card("Observed Destinations",
                       p(class = "table-guide", "Destination Airport = airport code observed in the January 2024 route sample."),
                       DTOutput("destination_table")),
            div(class = "research-note", h4("How could someone use this?"),
                tags$ul(
                  tags$li(strong("Travelers: "), "Compare delay exposure and alternative routes before choosing a connection. A high delay rate may justify more connection time, but it cannot predict an individual flight."),
                  tags$li(strong("Airlines: "), "Investigate airports where many route options coincide with higher delay exposure, then review operational causes."),
                  tags$li(strong("Airport planners: "), "Identify where further research on congestion, resilience, and passenger alternatives may be useful.")
                ))
  ),
  
  nav_panel("Research Notes",
            div(class = "hero", h2("Research Methodology"),
                p("Definitions, data limitations, and interpretation guidance.")),
            chart_card("How the measures are calculated",
                       tags$p(strong("Delay rate: "), "100 × delayed arriving flights (15+ minutes) / all arriving flights."),
                       tags$p(strong("Delay causes: "), "Total reported delay minutes for carrier, weather, NAS, security, and late aircraft."),
                       tags$p(strong("Connectivity: "), "Count of unique destinations per origin in the January 2024 route sample."),
                       tags$p(strong("Pearson r: "), "Linear association between sample connectivity and January 2024 delay rate across matched airports."),
                       tags$p(strong("Limitations: "), "The routes dataset is a sample; the airport map covers the contiguous U.S. with available coordinates. A correlation does not establish a causal relationship.")),
            chart_card("Data Validation", verbatimTextOutput("data_validation")),
            chart_card("Future Work and Reviews",
                       tags$p("Future work will focus on reviewing the dashboard with classmates and collecting feedback on chart readability, filters, and research interpretation."),
                       tags$p("Additional improvements could include more complete route coverage, accessibility testing, and comparing airport patterns across multiple months."))
  )
)

# 7. DASHBOARD SERVER ---------------------------------------------
server <- function(input, output, session) {
  
  # A single source of truth for the year/month filters.
  period_data <- reactive({
    data <- delay_data
    if (!identical(input$year, "all")) data <- data %>% filter(year == as.integer(input$year))
    if (!identical(input$month, "all")) data <- data %>% filter(month == as.integer(input$month))
    data
  })
  
  airline_data <- reactive({
    data <- period_data()
    if (!identical(input$airline, "all")) data <- data %>% filter(carrier_name == input$airline)
    data
  })
  
  # Airport focus is separate from rankings, so rankings still compare airports.
  focus_data <- reactive({
    data <- airline_data()
    if (!identical(input$airport, "all")) data <- data %>% filter(airport == input$airport)
    data
  })
  
  airport_summary <- reactive({
    airline_data() %>% group_by(airport) %>%
      summarise(flights = sum(arr_flights), delayed = sum(arr_del15),
                minutes = sum(arr_delay), .groups = "drop") %>%
      filter(flights > 0, flights >= input$minimum_flights) %>%
      mutate(rate = 100 * delayed / flights)
  })
  
  observeEvent(input$reset, {
    updateSelectInput(session, "year", selected = "all")
    updateSelectInput(session, "month", selected = "all")
    updateSelectInput(session, "airline", selected = "all")
    updateSelectInput(session, "airport", selected = "all")
    updateSelectInput(session, "map_metric", selected = "rate")
    updateSelectInput(session, "cause", selected = "all")
    updateSliderInput(session, "minimum_flights", value = 0)
  })
  
  period_label <- reactive({
    year_label <- if (identical(input$year, "all")) "2022–2024" else input$year
    month_label <- if (identical(input$month, "all")) "All months" else month.name[as.integer(input$month)]
    paste(month_label, year_label)
  })
  output$current_view <- renderText({
    paste(period_label(), "|", if (input$airline == "all") "All airlines" else input$airline,
          "|", if (input$airport == "all") "All airports" else input$airport)
  })
  output$comparison_period <- renderText(period_label())
  
  output$total_flights <- renderText(number_text(sum(focus_data()$arr_flights)))
  output$total_delayed <- renderText(number_text(sum(focus_data()$arr_del15)))
  output$overall_rate <- renderText(percent_text(rate_of(focus_data())))
  output$total_airports <- renderText(number_text(n_distinct(focus_data()$airport)))
  
  # Map and airport rankings use the selected period, airline, and volume threshold.
  output$airport_map <- renderLeaflet({
    data <- airport_summary() %>% inner_join(coordinates, by = "airport")
    validate(need(nrow(data) > 0, "No mapped airports for these selections."))
    data$value <- data[[input$map_metric]]
    palette <- colorNumeric(c("#47b8b3", "#f0bd69", "#d35b58"), domain = data$value)
    leaflet(data) %>% addTiles() %>% setView(lng = -97, lat = 38, zoom = 4) %>%
      addCircleMarkers(
        lng = ~longitude, lat = ~latitude, layerId = ~airport,
        radius = ~pmax(4, pmin(14, 3 + sqrt(flights) / 70)),
        color = ~ifelse(airport == input$airport, "#e28c27", "#ffffff"),
        weight = ~ifelse(airport == input$airport, 3, 1),
        fillColor = ~palette(value), fillOpacity = 0.85,
        popup = ~paste0("<b>", airport, "</b><br>Arrivals: ", number_text(flights),
                        "<br>Delayed: ", number_text(delayed),
                        "<br>Delay rate: ", sprintf("%.2f%%", rate))) %>%
      addLegend("bottomright", pal = palette, values = ~value,
                title = names(metric_names)[match(input$map_metric, metric_names)])
  })
  observeEvent(input$airport_map_marker_click, {
    id <- input$airport_map_marker_click$id
    if (!is.null(id) && id %in% delay_data$airport) updateSelectInput(session, "airport", selected = id)
  })
  
  output$airport_ranking <- renderPlotly({
    data <- airport_summary() %>%
      slice_max(order_by = .data[[input$map_metric]], n = 12, with_ties = FALSE) %>%
      arrange(.data[[input$map_metric]])
    if (!nrow(data)) return(empty_plot())
    data$value <- data[[input$map_metric]]
    data$airport_name <- airport_label(data$airport)
    # Full airport names appear on the y-axis; codes remain for identification.
    plot_ly(
      data,
      x = ~value,
      y = ~factor(airport_name, levels = airport_name),
      type = "bar",
      orientation = "h",
      text = ~paste0(airport_name, "<br>Value: ", round(value, 2)),
      hoverinfo = "text",
      marker = list(
        color = ifelse(data$airport == input$airport, "#e5a04d", "#168e9b")
      )
    ) %>%
      layout(
        xaxis = list(title = names(metric_names)[match(input$map_metric, metric_names)]),
        yaxis = list(title = "", automargin = TRUE, tickfont = list(size = 11)),
        margin = list(l = 245, r = 20, t = 25, b = 60)
      )
  })
  
  output$monthly_trend <- renderPlotly({
    data <- focus_data() %>% group_by(year, month) %>%
      summarise(flights = sum(arr_flights), delayed = sum(arr_del15), .groups = "drop") %>%
      filter(flights > 0) %>%
      mutate(date = as.Date(sprintf("%04d-%02d-01", year, month)), rate = 100 * delayed / flights) %>%
      arrange(date)
    if (!nrow(data)) return(empty_plot())
    plot_ly(data, x = ~date, y = ~rate, type = "scatter", mode = "lines+markers",
            line = list(color = "#168e9b", width = 3),
            text = ~paste0(format(date, "%B %Y"), "<br>Delay rate: ", sprintf("%.2f%%", rate),
                           "<br>Arrivals: ", number_text(flights)), hoverinfo = "text") %>%
      layout(xaxis = list(title = "Month", type = "date"), yaxis = list(title = "Delay rate (%)", automargin = TRUE), margin = list(l = 95, r = 25, t = 35, b = 65))
  })
  
  output$delay_causes <- renderPlotly({
    data <- focus_data()
    if (!nrow(data)) return(empty_plot())
    causes <- data.frame(cause = names(cause_names),
                         minutes = vapply(cause_names, function(x) sum(data[[x]], na.rm = TRUE), numeric(1))) %>%
      arrange(minutes)
    colors <- if (input$cause == "all") rep("#168e9b", nrow(causes)) else
      ifelse(causes$cause == input$cause, "#e5a04d", "#b6d5d8")
    plot_ly(causes, x = ~minutes, y = ~factor(cause, levels = cause),
            type = "bar", orientation = "h", marker = list(color = colors)) %>%
      layout(xaxis = list(title = "Delay minutes"), yaxis = list(title = "", automargin = TRUE), margin = list(l = 155, r = 25, t = 35, b = 65))
  })
  
  output$seasonal_heatmap <- renderPlotly({
    data <- focus_data() %>% group_by(year, month) %>%
      summarise(flights = sum(arr_flights), delayed = sum(arr_del15), .groups = "drop") %>%
      filter(flights > 0) %>% mutate(rate = 100 * delayed / flights)
    if (!nrow(data)) return(empty_plot())
    years <- sort(unique(data$year))
    months <- sort(unique(data$month))
    z <- matrix(NA_real_, nrow = length(years), ncol = length(months))
    for (i in seq_len(nrow(data))) {
      z[match(data$year[i], years), match(data$month[i], months)] <- data$rate[i]
    }
    plot_ly(x = month.abb[months], y = as.character(years), z = z, type = "heatmap",
            colors = c("#e5f3f5", "#7dc7cb", "#176e82"),
            colorbar = list(title = "Delay %")) %>%
      layout(xaxis = list(title = "Month"), yaxis = list(title = "Year", type = "category"))
  })
  
  output$airline_chart <- renderPlotly({
    data <- period_data()
    if (input$airport != "all") data <- data %>% filter(airport == input$airport)
    summary <- data %>% group_by(carrier_name) %>%
      summarise(flights = sum(arr_flights), delayed = sum(arr_del15), .groups = "drop") %>%
      filter(flights > 0) %>% mutate(rate = 100 * delayed / flights) %>% arrange(rate)
    if (!nrow(summary)) return(empty_plot())
    colors <- ifelse(summary$carrier_name == input$airline, "#e5a04d", "#168e9b")
    plot_ly(summary, x = ~rate, y = ~factor(carrier_name, levels = carrier_name),
            type = "bar", orientation = "h", marker = list(color = colors)) %>%
      layout(xaxis = list(title = "Delay rate (%)"), yaxis = list(title = "", automargin = TRUE), margin = list(l = 155, r = 25, t = 35, b = 65))
  })
  
  output$airport_table <- renderDT({
    datatable(
      airport_summary() %>%
        arrange(desc(flights)) %>%
        mutate(rate = round(rate, 2)) %>%
        rename(
          "Airport" = airport,
          "Arriving Flights" = flights,
          "Delayed Flights" = delayed,
          "Delay Minutes" = minutes,
          "Delay Rate (%)" = rate
        ),
      rownames = FALSE,
      options = list(pageLength = 8, scrollX = TRUE, autoWidth = TRUE)
    )
  })
  output$download_data <- downloadHandler(
    filename = function() paste0("AeroViz_", Sys.Date(), ".csv"),
    content = function(file) write_csv(focus_data(), file)
  )
  
  # Comparison intentionally uses only the global year/month selection.
  comparison_summary <- reactive({
    period_data() %>% filter(airport %in% c(input$airport_a, input$airport_b)) %>%
      group_by(airport) %>%
      summarise(flights = sum(arr_flights), delayed = sum(arr_del15),
                delay_minutes = sum(arr_delay), .groups = "drop") %>%
      filter(flights > 0) %>% mutate(delay_rate = 100 * delayed / flights)
  })
  output$comparison_bar <- renderPlotly({
    data <- comparison_summary()
    if (!nrow(data)) return(empty_plot())
    plot_ly(data, x = ~airport, y = ~delay_rate, type = "bar",
            marker = list(color = "#168e9b")) %>%
      layout(xaxis = list(title = "Airport"), yaxis = list(title = "Delay rate (%)", automargin = TRUE), margin = list(l = 95, r = 25, t = 35, b = 65))
  })
  output$comparison_trend <- renderPlotly({
    data <- period_data() %>% filter(airport %in% c(input$airport_a, input$airport_b)) %>%
      group_by(airport, year, month) %>%
      summarise(flights = sum(arr_flights), delayed = sum(arr_del15), .groups = "drop") %>%
      filter(flights > 0) %>%
      mutate(date = as.Date(sprintf("%04d-%02d-01", year, month)), rate = 100 * delayed / flights)
    if (!nrow(data)) return(empty_plot())
    plot_ly(data, x = ~date, y = ~rate, color = ~airport, type = "scatter", mode = "lines+markers") %>%
      layout(xaxis = list(title = "Month", type = "date"), yaxis = list(title = "Delay rate (%)", automargin = TRUE), margin = list(l = 95, r = 25, t = 35, b = 65))
  })
  output$comparison_table <- renderDT({
    datatable(
      comparison_summary() %>%
        mutate(delay_rate = round(delay_rate, 2)) %>%
        rename(
          "Airport" = airport,
          "Arriving Flights" = flights,
          "Delayed Flights" = delayed,
          "Delay Minutes" = delay_minutes,
          "Delay Rate (%)" = delay_rate
        ),
      rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE)
    )
  })
  
  # External links to public airport reviews (no API key needed).
  output$review_name_a <- renderText(airport_label(input$airport_a))
  output$review_name_b <- renderText(airport_label(input$airport_b))
  
  output$review_link_a <- renderUI({
    tags$a(
      "View Public Reviews on Google Maps",
      href = google_review_url(input$airport_a),
      target = "_blank",
      rel = "noopener noreferrer",
      class = "btn btn-outline-primary"
    )
  })
  
  output$review_link_b <- renderUI({
    tags$a(
      "View Public Reviews on Google Maps",
      href = google_review_url(input$airport_b),
      target = "_blank",
      rel = "noopener noreferrer",
      class = "btn btn-outline-primary"
    )
  })
  
  # Connectivity always uses January 2024, independently of other filters.
  correlation_value <- reactive({
    data <- january_data %>% filter(is.finite(destinations), is.finite(delay_rate))
    if (nrow(data) < 3 || sd(data$destinations) == 0 || sd(data$delay_rate) == 0) return(NA_real_)
    cor(data$destinations, data$delay_rate)
  })
  output$matched_airports <- renderText(number_text(nrow(january_data)))
  output$route_count <- renderText(number_text(nrow(route_data)))
  output$correlation <- renderText({
    r <- correlation_value()
    if (!is.finite(r)) "N/A" else sprintf("r = %.4f", r)
  })
  output$correlation_explanation <- renderText({
    r <- correlation_value()
    if (!is.finite(r)) return("There is not enough variation in the matched sample to calculate a meaningful correlation.")
    strength <- if (abs(r) < 0.2) "very weak" else if (abs(r) < 0.4) "weak" else
      if (abs(r) < 0.6) "moderate" else if (abs(r) < 0.8) "strong" else "very strong"
    direction <- if (r > 0) "positive" else if (r < 0) "negative" else "near-zero"
    tendency <- if (r > 0) "slightly higher" else if (r < 0) "slightly lower" else "no consistent difference in"
    paste0("The observed Pearson correlation is ", sprintf("%.4f", r), " (", strength, " ", direction,
           " association). In this January 2024 sample, airports with more observed destinations tended to have ",
           tendency, " delay rates. This pattern alone is not reliable enough to predict a specific airport's delays or determine whether connectivity causes delays. Travelers should also compare actual flight schedules, connection time, and other airport conditions.")
  })
  
  output$connectivity_scatter <- renderPlotly({
    data <- january_data %>% filter(is.finite(destinations), is.finite(delay_rate))
    if (!nrow(data)) return(empty_plot())
    p <- ggplot(data, aes(x = destinations, y = delay_rate,
                          text = paste0("Airport: ", airport, "<br>Destinations: ", destinations,
                                        "<br>Delay rate: ", round(delay_rate, 2), "%"),
                          key = airport)) +
      geom_point(aes(size = flights), color = "#168e9b", alpha = 0.65) +
      geom_smooth(method = "lm", se = FALSE, color = "#d78353") +
      labs(x = "Unique observed destinations", y = "January 2024 delay rate (%)",
           size = "Arriving flights") + theme_minimal()
    ggplotly(p, tooltip = "text", source = "airport_scatter") %>%
      event_register("plotly_click")
  })
  observeEvent(plotly::event_data("plotly_click", source = "airport_scatter"), {
    click <- plotly::event_data("plotly_click", source = "airport_scatter")
    selected <- click$key
    if (length(selected) && !is.na(selected[1]) && selected[1] %in% route_data$origin) {
      updateSelectInput(session, "hub", selected = selected[1])
    }
  })
  output$connectivity_ranking <- renderPlotly({
    data <- connectivity_data %>% slice_max(destinations, n = 12, with_ties = FALSE) %>%
      arrange(destinations)
    if (!nrow(data)) return(empty_plot())
    plot_ly(data, x = ~destinations, y = ~factor(airport, levels = airport),
            type = "bar", orientation = "h", marker = list(color = "#168e9b")) %>%
      layout(xaxis = list(title = "Unique observed destinations"), yaxis = list(title = "", automargin = TRUE), margin = list(l = 155, r = 25, t = 35, b = 65))
  })
  
  output$airport_interpretation <- renderUI({
    row <- january_data %>% filter(airport == input$hub)
    if (!nrow(row)) return(p("No matched January 2024 delay record for this airport. The route map may still show observed connections."))
    national_rate <- 100 * sum(january_data$delayed) / sum(january_data$flights)
    difference <- row$delay_rate[1] - national_rate
    direction <- if (difference > 0.5) "above" else if (difference < -0.5) "below" else "close to"
    p(paste0(input$hub, " has ", row$destinations[1], " observed destinations and a January 2024 delay rate of ",
             sprintf("%.2f%%", row$delay_rate[1]), ". This is ", direction,
             " the flight-weighted average of ", sprintf("%.2f%%", national_rate),
             " across the matched airports. Use this to compare options, not to predict individual flights."))
  })
  
  output$network_map <- renderLeaflet({
    origin <- coordinates %>% filter(airport == input$hub)
    dests <- route_data %>% filter(origin == input$hub) %>%
      inner_join(coordinates, by = c("dest" = "airport"))
    validate(need(nrow(origin) == 1, "No coordinates available for the selected origin."),
             need(nrow(dests) > 0, "No mapped destinations for this airport."))
    map <- leaflet() %>% addTiles() %>%
      setView(lng = origin$longitude[1], lat = origin$latitude[1], zoom = 4)
    for (i in seq_len(nrow(dests))) {
      map <- addPolylines(map,
                          lng = c(origin$longitude[1], dests$longitude[i]),
                          lat = c(origin$latitude[1], dests$latitude[i]),
                          color = "#168e9b", weight = 1.2, opacity = 0.45)
    }
    map %>% addCircleMarkers(lng = dests$longitude, lat = dests$latitude,
                             radius = 4, color = "#168e9b", stroke = FALSE,
                             popup = paste("Destination:", dests$dest)) %>%
      addCircleMarkers(lng = origin$longitude, lat = origin$latitude,
                       radius = 9, color = "#e6a04c", stroke = FALSE,
                       popup = paste("Origin:", input$hub))
  })
  output$destination_table <- renderDT({
    datatable(
      route_data %>%
        filter(origin == input$hub) %>%
        select(dest) %>%
        arrange(dest) %>%
        rename("Destination Airport" = dest),
      rownames = FALSE, options = list(pageLength = 8)
    )
  })
  output$data_validation <- renderText({
    paste0("Delay records (2022–2024): ", number_text(nrow(delay_data)),
           "\nJanuary 2024 origin–destination pairs: ", number_text(nrow(route_data)),
           "\nMatched January airports: ", number_text(nrow(january_data)),
           "\nContiguous U.S. airport coordinates: ", number_text(nrow(coordinates)),
           "\nCorrelation: ", if (is.finite(correlation_value())) sprintf("%.4f", correlation_value()) else "N/A")
  })
}

# 8. START THE APP ------------------------------------------------
shinyApp(ui = ui, server = server)
