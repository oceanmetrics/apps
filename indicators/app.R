# libraries ----
librarian::shelf(
  bslib, DBI, dplyr, duckdb, glue, here, purrr, readr, sf, shiny, stringr,
  terra, tibble, tidyr, RPostgres)

# TODO:
# - [ ] page_navbar(); https://rstudio.github.io/bslib/reference/navset.html#page-navbar-
# - [ ] maplibre() with pmtiles from map.navigatormap.org; check at pmtiles.io
# - [ ] improve tooltip and legend; https://walker-data.com/mapgl/reference/concat.html
# - [ ] mapboxgl() with wdpar; https://prioritizr.github.io/wdpar/articles/wdpar.html

# variables, paths ----
title          <- "Indicators"
verbose        <- T
is_server      <-  Sys.info()[["sysname"]] == "Linux"
dir_private    <- ifelse(is_server, "/share/private", "~/My Drive/private")
db_pass_txt    <- glue("{dir_private}/msens-db_admin-pass.txt")
mapbox_tkn_txt <- glue("{dir_private}/mapbox_token_bdbest.txt")
lyrs_csv       <- here("indicators/layers.csv")
# the public storage host (cloudflare r2 behind the storage worker): the one place this repo names it.
# the s3 bucket is retired; tests/testthat/test-storage.R fails if executed code names it again
STORAGE_BASE   <- "https://storage.oceanmetrics.io"
# the file was at the bucket root on s3 until 2026-12; the storage worker serves named prefixes only, so it
#   was copied to indicators/legacy/ (see the README.md in that folder)
pmtiles_url    <- glue("{STORAGE_BASE}/indicators/legacy/indicators.pmtiles")

# load mapgl with mapbox token ----
stopifnot(file.exists(mapbox_tkn_txt))
Sys.setenv(MAPBOX_PUBLIC_TOKEN=readLines(mapbox_tkn_txt))
librarian::shelf(
  mapgl)

# layers ----

if (file.exists(lyrs_csv)) {
  d_lyrs <- read_csv(lyrs_csv)
} else {
  stopifnot(file.exists(db_pass_txt))
  
  con <- DBI::dbConnect(
    RPostgres::Postgres(),
    dbname   = "msens",
    host     = ifelse(is_server, "postgis", "localhost"),
    port     = 5432,
    user     = "admin",
    password = readLines(db_pass_txt),
    options  ="-c search_path=oceanmetrics,public")
  
  tbl(con, "ds_indicators_lyrs") |>
    collect() |> 
    write_csv(lyrs_csv)
}
d_lyrs <- read_csv(lyrs_csv)

lyr_groups  <- sort(unique(d_lyrs$group))
lyr_seasons <- sort(unique(d_lyrs$season))
lyr_vars    <- c(
  "species richness" = "WeightedRichShape",
  "uncertainty"      = "CumulativeUncertainty")

# ui -----
light <- bs_theme()
dark  <- bs_theme()
ui <- page_sidebar(
  tags$head(tags$style(HTML(
    ".mapboxgl-popup-content{color:black;}" ))),
  title   = title,
  sidebar = sidebar(
    selectInput(
      "sel_group",
      "Group",
      choices = lyr_groups),
    selectInput(
      "sel_season",
      "Season",
      choices = lyr_seasons),
    selectInput(
      "sel_var",
      "Metric",
      choices = lyr_vars),
    # input_switch(
    #   "tgl_sphere", "Sphere", T ),
    input_dark_mode(
      id = "tgl_dark", mode = "dark")),
  card(
    full_screen = TRUE,
    mapboxglOutput("map") ) )
    # maplibreOutput("map") ) )

server <- function(input, output, session) {

  # TODO: update proxymap if lyr changes

  # get_lyr() -----
  get_lyr <- reactive({
    req(input$sel_group, input$sel_season, input$sel_var)

    d_lyrs |>
      filter(
        group  == input$sel_group,
        season == input$sel_season,
        type   == input$sel_var) |>
      slice(1)
  })

  # map ----
  output$map <- renderMapboxgl({

    req(input$sel_group, input$sel_season, input$sel_var)

    d_lyr   <- get_lyr()
    lyr_key <- d_lyr$key
    # pmtiles field name: Ind_{type}_{season}_{group}_{field}
    lyr_col <- glue("Ind_{d_lyr$type}_{d_lyr$season}_{d_lyr$group}_{d_lyr$field}")

    n_cols <- 11
    cols   <- rev(RColorBrewer::brewer.pal(n_cols, "Spectral"))
    rng    <- d_lyr |> select(value_min, value_max) |> as.numeric()
    brks   <- seq(rng[1], rng[2], length.out = n_cols)

    # maplibre(
    #   style      = carto_style("voyager"),
    mapboxgl(
      style      = mapbox_style("dark"),
      # projection = ifelse(input$tgl_sphere, "globe", "mercator")) |>
      projection = "globe") |>
      fit_bounds(c(-97.86628, 11.76369, -43.88875, 56.52494)) |>
      add_pmtiles_source(
        id         = "vect_src",
        url        = pmtiles_url,
        promote_id = "FID") |>
      add_fill_layer(
        id           = "vect_ply",
        source       = "vect_src",
        source_layer = "indicators",
        fill_color = interpolate(
          column = lyr_col,
          values = brks,
          stops  = cols ),
        fill_opacity = 0.7,
        tooltip = number_format(
          get_column(lyr_col),
          maximum_fraction_digits = 2 ),
        popup = concat(
          "layer key: ", lyr_key    , "<br>
           feature id: ", get_column("FID"), "<br>
           value: ", number_format(
             get_column(lyr_col),
             maximum_fraction_digits = 2 ) ),
        hover_options = list(
          fill_color   = "cyan",
          fill_opacity = 1 )) |>
      mapgl::add_legend(
        d_lyr$description,
        values   = rng |> signif(digits = 2),
        colors   = cols,
        position = "bottom-right") |>
      add_fullscreen_control(
        position = "top-left") |>
      add_navigation_control() |>
      add_scale_control()

  })

  observeEvent(input$map_click, {
    # mapboxgl_proxy("map")
    if (verbose){
      message(": input$map_click", str(input$map_click))
      message(": input$map_center", str(input$map_center))
      message(": input$map_zoom", str(input$map_zoom))
      message(": input$map_bbox", str(input$map_bbox))
    }
  })
}

shinyApp(ui, server)
