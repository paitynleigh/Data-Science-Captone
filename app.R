# app.R: Rental Registry Access Dashboard (notebook theme)
# Folder needs: app.R, city_rental_registry_access_v4.csv, city_photos.csv
# Run with: shiny::runApp()

library(shiny)
library(leaflet)
library(readr)
library(dplyr)
library(stringr)
library(tibble)

cities <- read_csv("city_rental_registry_access_v4.csv", show_col_types = FALSE)

coords <- tribble(
  ~city,           ~lat,    ~lng,
  "New York",      40.7128,  -74.0060,
  "Los Angeles",   34.0522, -118.2437,
  "Chicago",       41.8781,  -87.6298,
  "Houston",       29.7604,  -95.3698,
  "Phoenix",       33.4484, -112.0740,
  "Philadelphia",  39.9526,  -75.1652,
  "San Antonio",   29.4241,  -98.4936,
  "San Diego",     32.7157, -117.1611,
  "Dallas",        32.7767,  -96.7970,
  "Jacksonville",  30.3322,  -81.6557,
  "Fort Worth",    32.7555,  -97.3308,
  "San Jose",      37.3382, -121.8863,
  "Austin",        30.2672,  -97.7431,
  "Charlotte",     35.2271,  -80.8431,
  "Columbus",      39.9612,  -82.9988,
  "Indianapolis",  39.7684,  -86.1581,
  "San Francisco", 37.7749, -122.4194,
  "Seattle",       47.6062, -122.3321,
  "Denver",        39.7392, -104.9903,
  "Oklahoma City", 35.4676,  -97.5164,
  "Nashville",     36.1627,  -86.7816,
  "Washington",    38.9072,  -77.0369,
  "El Paso",       31.7619, -106.4850,
  "Las Vegas",     36.1699, -115.1398,
  "Boston",        42.3601,  -71.0589,
  "Memphis",       35.1495,  -90.0490
)

photos <- if (file.exists("city_photos.csv")) {
  read_csv("city_photos.csv", show_col_types = FALSE)
} else {
  tibble(city = character(), image_url = character(), credit = character(),
         license = character(), license_url = character(), source_page = character())
}

score_cols <- c("0" = "#440154", "1" = "#414487", "2" = "#2a788e",
                "3" = "#22a884", "4" = "#7ad151", "5" = "#fde725")
short_labels <- c("0  No registry found", "1  Narrow program",
                  "2  Collected, not shared", "3  Properties, no owners",
                  "4  Names, not linkable", "5  Owners tied to buildings")

dat <- cities |>
  mutate(score = as.integer(score)) |>
  left_join(coords, by = "city") |>
  left_join(photos, by = "city") |>
  mutate(fill = unname(score_cols[as.character(score)]))

stopifnot(!anyNA(dat$lat), !anyNA(dat$score))

levels_tbl <- tibble(
  score = 5:0,
  meaning = c("Bulk download names owners tied to properties",
              "Bulk data names a business or manager, but owner portfolios can't be reliably built",
              "Public property-level information, but owners can't be identified",
              "A broad registry exists, but the public can't get the data",
              "A narrow, voluntary, or violators-only program",
              "No registry found, or state law blocks one")
) |>
  left_join(distinct(dat, score, score_phrase), by = "score")

parse_links <- function(x) {
  if (is.na(x) || !nzchar(x)) return(tibble(title = character(), url = character()))
  parts <- str_split(x, ";")[[1]]
  tibble(
    title = str_trim(str_extract(parts, "^[^|]+")),
    url   = str_trim(str_extract(parts, "[^|]+$"))
  ) |>
    filter(str_detect(url, "^https?://"))
}

link_tag <- function(url, label) {
  if (is.na(url) || !str_detect(url, "^https?://")) return(label)
  tags$a(href = url, target = "_blank", rel = "noopener noreferrer", label)
}

paperclip <- HTML(paste0(
  "<svg class='clip' viewBox='0 0 32 80' width='30' height='74' aria-hidden='true'>",
  "<path d='M10 26 V62 a8 8 0 0 0 16 0 V16 a11 11 0 0 0 -22 0 V58' ",
  "fill='none' stroke='#7b8794' stroke-width='3.5' stroke-linecap='round'/></svg>"))

css <- "
html { font-size: 16px; }
body { margin: 0; font-family: 'Fraunces', Georgia, 'Times New Roman', serif; color: #2b2118; background: #fcf5d8; }
.app { display: flex; height: 100vh; }
.left { flex: 1.25; position: relative; min-width: 0; height: 100vh; }
#map { height: 100% !important; }
.info.legend { font-family: 'Patrick Hand', 'Comic Sans MS', cursive; font-size: 15px; background: rgba(252,245,216,.94); }
.leaflet-tooltip { font-family: 'Patrick Hand', 'Comic Sans MS', cursive; }
.right { flex: 1; min-width: 380px; max-width: 600px; height: 100vh; display: flex; flex-direction: column; overflow: hidden;
         background: #fcf5d8; border-left: 5px double #e0a095; box-shadow: -4px 0 12px rgba(0,0,0,.08); }
.head { flex: none; padding: 14px 22px 4px; }
#panel { flex: 1; min-height: 0; display: flex; flex-direction: column; }
.cityview { flex: 1; min-height: 0; display: flex; flex-direction: column; padding: 0 22px 14px; overflow-y: auto; }
h1 { font-family: 'Fraunces', Georgia, serif; font-weight: 900; font-size: 1.55rem; line-height: 1.12; margin: 0 0 6px; }
h2.city-name { font-family: 'Fraunces', Georgia, serif; font-weight: 900; font-size: 1.45rem; line-height: 1.1; margin: 8px 2px 0; }
h3 { font-family: 'Fraunces', Georgia, serif; font-weight: 800; font-size: 1.2rem; margin: 0 0 6px; }
.sub { font-size: .98rem; margin: 0 0 8px; line-height: 1.4; }
.controls { display: flex; gap: 10px; align-items: flex-end; margin-bottom: 4px; }
.controls .form-group { flex: 1; margin: 0; }
.controls label { font-family: 'Patrick Hand', 'Comic Sans MS', cursive; font-size: 1.15rem; font-weight: 400; color: #6b4a2f; margin-bottom: 2px; }
.controls select { width: 100%; height: auto !important; min-height: 38px; line-height: 1.3; font-family: inherit; font-size: .95rem;
                   padding: 6px 10px; border: 2px solid #5b4636; border-radius: 4px; background: #fffdf2; box-sizing: border-box; }
.btn-reset { font-family: 'Patrick Hand', 'Comic Sans MS', cursive; font-size: 1.1rem; padding: 5px 12px; min-height: 38px; border: 2px solid #5b4636;
             background: #fffdf2; border-radius: 4px; cursor: pointer; }
.btn-reset:hover { background: #fff3b0; }

.toprow { display: flex; gap: 14px; align-items: flex-start; flex: none; }
.polaroid { position: relative; flex: 1.15; background: #fffdf6; margin: 16px 0 0; padding: 8px 8px 8px; box-shadow: 2px 5px 12px rgba(0,0,0,.25); transform: rotate(.8deg); }
.polaroid::before, .polaroid::after { content: ''; position: absolute; top: -10px; width: 60px; height: 20px; background: rgba(236,214,150,.8); box-shadow: 0 1px 2px rgba(0,0,0,.15); }
.polaroid::before { left: 12px; transform: rotate(-6deg); }
.polaroid::after { right: 12px; transform: rotate(5deg); }
.photo { height: clamp(100px, 19vh, 170px); background: linear-gradient(135deg, #8d7b68, #c9b79c); overflow: hidden; }
.photo img { width: 100%; height: 100%; object-fit: cover; display: block; }
.credit { font-family: 'Patrick Hand', 'Comic Sans MS', cursive; font-size: .8rem; color: #6a5a48; margin: 3px 2px 0; line-height: 1.2; }
.credit a { color: #6a5a48; }

.sticky { position: relative; flex: 1; background: #ffe66d; margin: 30px 4px 0 0; padding: 18px 14px 12px; transform: rotate(-1.5deg);
          box-shadow: 2px 6px 12px rgba(0,0,0,.28); font-family: 'Patrick Hand', 'Comic Sans MS', cursive; color: #3b2f1e; }
.clip { position: absolute; top: -30px; left: 18px; }
.sticky-row { display: flex; align-items: center; gap: 8px; }
.num { display: inline-flex; width: 54px; height: 54px; border-radius: 50%; align-items: center; justify-content: center;
       font-family: 'Patrick Hand', 'Comic Sans MS', cursive; font-size: 2.1rem; color: #111; border: 3px solid #222; flex: none; }
.outof { font-size: 1.5rem; }
.phrase { font-family: 'Patrick Hand', 'Comic Sans MS', cursive; font-size: 1.15rem; line-height: 1.2; margin: 8px 0 0; }

.field { margin: 10px 0 0; line-height: 1.4; font-size: .95rem; flex: none; }
.field .label { font-family: 'Patrick Hand', 'Comic Sans MS', cursive; font-weight: 400; font-size: 1.2rem; color: #8a4b2a; }
.field ul { margin: 2px 0 0; padding-left: 20px; }
.field li { margin-bottom: 2px; }
.field a { color: #7a3b17; }
.story { margin-top: 12px; padding-top: 8px; border-top: 2px dashed #cdb98a; flex: 1 1 auto; min-height: 90px; overflow-y: auto; }
.story p { margin: 0; font-size: 1rem; line-height: 26px; padding-top: 1px;
           background-image: repeating-linear-gradient(transparent, transparent 25px, #e8dba9 25px, #e8dba9 26px); }

table.levels { border-collapse: collapse; width: 100%; font-size: .92rem; margin-top: 4px; }
table.levels td { padding: 7px 8px 7px 0; border-top: 1px dashed #cdb98a; vertical-align: top; line-height: 1.3; }
.chip { display: inline-flex; width: 26px; height: 26px; border-radius: 50%; border: 2px solid #222; align-items: center; justify-content: center;
        font-family: 'Patrick Hand', 'Comic Sans MS', cursive; font-size: 1.05rem; }
.note { font-size: .88rem; margin-top: 10px; line-height: 1.45; color: #4a3d2e; }

@media (max-width: 800px) {
  .app { flex-direction: column; height: auto; }
  .left { height: 55vh; flex: none; }
  .right { max-width: none; min-width: 0; height: auto; overflow: visible; border-left: none; }
  #panel { display: block; }
  .cityview { overflow: visible; }
  .story { overflow: visible; }
}
"

fonts <- tags$link(
  rel = "stylesheet",
  href = paste0("https://fonts.googleapis.com/css2?family=Fraunces:opsz,wght@9..144,400;9..144,700;9..144,900",
                "&family=Patrick+Hand&display=swap"))

city_choices <- {
  o <- order(dat$city)
  c("Choose a city" = "", setNames(dat$city[o], paste0(dat$city[o], ", ", dat$state[o])))
}

ui <- fluidPage(
  title = "Who Owns Your City's Rentals?",
  tags$head(fonts, tags$style(HTML(css))),
  div(class = "app",
      div(class = "left", leafletOutput("map", width = "100%", height = "100%")),
      div(class = "right",
          div(class = "head",
              h1("Can you find out who owns your city's rentals?"),
              p(class = "sub", "Click a city on the map, or pick one below, to see how open its rental housing data is."),
              div(class = "controls",
                  selectInput("city_pick", "Jump to a city", choices = city_choices, selectize = FALSE),
                  actionButton("reset", "Back to U.S.", class = "btn-reset"))),
          uiOutput("panel")))
)

server <- function(input, output, session) {
  selected <- reactiveVal(NULL)
  
  output$map <- renderLeaflet({
    leaflet(dat, options = leafletOptions(minZoom = 3)) |>
      addTiles(
        urlTemplate = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}",
        attribution = "Tiles &copy; Esri, HERE, Garmin, OpenStreetMap contributors",
        options = tileOptions(maxZoom = 16)
      ) |>
      setView(lng = -96, lat = 38.5, zoom = 4) |>
      addCircleMarkers(
        lng = ~lng, lat = ~lat, layerId = ~city,
        radius = 9, weight = 1.5, color = "#222222",
        fillColor = ~fill, fillOpacity = 0.95,
        label = ~paste0(city, ", ", state, " (score ", score, ")"),
        labelOptions = labelOptions(textsize = "15px")
      ) |>
      addLegend(position = "bottomleft", colors = unname(score_cols),
                labels = short_labels, title = "Access score", opacity = 1)
  })
  
  select_city <- function(id) {
    if (identical(selected(), id)) return(invisible())
    row <- dat |> filter(city == id)
    if (nrow(row) != 1) return(invisible())
    selected(id)
    updateSelectInput(session, "city_pick", selected = id)
    leafletProxy("map") |>
      clearGroup("sel") |>
      addCircleMarkers(lng = row$lng, lat = row$lat, radius = 17,
                       color = "#000000", weight = 3, fill = FALSE,
                       group = "sel", options = pathOptions(interactive = FALSE)) |>
      flyTo(lng = row$lng, lat = row$lat, zoom = 10)
  }
  
  observeEvent(input$map_marker_click, select_city(input$map_marker_click$id))
  observeEvent(input$city_pick, if (nzchar(input$city_pick)) select_city(input$city_pick))
  
  observeEvent(input$reset, {
    selected(NULL)
    updateSelectInput(session, "city_pick", selected = "")
    leafletProxy("map") |> clearGroup("sel") |> flyTo(lng = -96, lat = 38.5, zoom = 4)
  })
  
  output$panel <- renderUI({
    id <- selected()
    
    if (is.null(id)) {
      return(div(class = "cityview",
                 h3("How scores work"),
                 tags$table(class = "levels",
                            lapply(seq_len(nrow(levels_tbl)), function(i) {
                              tags$tr(
                                tags$td(span(class = "chip",
                                             style = paste0("background:", score_cols[as.character(levels_tbl$score[i])]),
                                             levels_tbl$score[i])),
                                tags$td(tags$strong(levels_tbl$score_phrase[i]), tags$br(), levels_tbl$meaning[i]))
                            })),
                 p(class = "note",
                   "Scores reflect what could be found in public sources in December 2026. ",
                   "A low score means a registry or public dataset was not found, not that a city has confirmed none exists. ",
                   "Policies and datasets change, so check the links for each city.")))
    }
    
    r <- dat |> filter(city == id)
    links <- parse_links(r$further_research)
    has_photo <- !is.na(r$image_url) && nzchar(r$image_url)
    
    div(class = "cityview",
        div(class = "toprow",
            div(class = "polaroid",
                div(class = "photo",
                    if (has_photo) tags$img(src = r$image_url, alt = paste("Photo of", r$city))),
                h2(class = "city-name", paste0(r$city, ", ", r$state)),
                if (has_photo) p(class = "credit",
                                 "Photo: ", ifelse(is.na(r$credit), "Wikimedia Commons contributor", r$credit), " | ",
                                 link_tag(r$license_url, r$license), " | ", link_tag(r$source_page, "Wikimedia Commons"))),
            div(class = "sticky", paperclip,
                div(class = "sticky-row",
                    span(class = "num", style = paste0("background:", r$fill), r$score),
                    span(class = "outof", "/ 5")),
                p(class = "phrase", r$score_phrase))),
        div(class = "field", span(class = "label", "Relevant Policy: "), r$relevant_policy),
        if (nrow(links) > 0) div(class = "field",
                                 span(class = "label", "Further research:"),
                                 tags$ul(lapply(seq_len(nrow(links)), function(i) tags$li(link_tag(links$url[i], links$title[i]))))),
        div(class = "story", h3("This city's story"), tags$p(r$notes)))
  })
}

shinyApp(ui, server)
