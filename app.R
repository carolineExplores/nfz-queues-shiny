library(shiny)
library(bslib)
library(dplyr)
library(tibble)
library(plotly)
library(DT)
library(leaflet)
library(sf)

source("R/fetch_nfz_api.R")
source("R/validate_data.R")

cache_path <- "data/nfz_cache.rds"
voiv_path <- "data/voivodeships.rds"

default_benefits <- c("diabetolog", "endokrynolog", "kardiolog", "okulist", "rehabilitacja")

benefit_labels <- c(
  "diabetolog" = "Diabetolog",
  "endokrynolog" = "Endokrynolog",
  "kardiolog" = "Kardiolog",
  "okulist" = "Okulista",
  "rehabilitacja" = "Rehabilitacja"
)

format_benefit_choices <- function(vals) {
  vals <- sort(unique(na.omit(as.character(vals))))
  vals <- vals[nzchar(vals)]
  labels <- unname(benefit_labels[vals])
  labels <- ifelse(is.na(labels), vals, labels)
  c("Wszystkie" = "", setNames(vals, labels))
}

province_names <- c(
  "02" = "Dolnośląskie",
  "04" = "Kujawsko-pomorskie",
  "06" = "Lubelskie",
  "08" = "Lubuskie",
  "10" = "Łódzkie",
  "12" = "Małopolskie",
  "14" = "Mazowieckie",
  "16" = "Opolskie",
  "18" = "Podkarpackie",
  "20" = "Podlaskie",
  "22" = "Pomorskie",
  "24" = "Śląskie",
  "26" = "Świętokrzyskie",
  "28" = "Warmińsko-mazurskie",
  "30" = "Wielkopolskie",
  "32" = "Zachodniopomorskie"
)

province_choices <- c(
  "Wszystkie" = "",
  "Dolnośląskie (02)" = "02",
  "Kujawsko-pomorskie (04)" = "04",
  "Lubelskie (06)" = "06",
  "Lubuskie (08)" = "08",
  "Łódzkie (10)" = "10",
  "Małopolskie (12)" = "12",
  "Mazowieckie (14)" = "14",
  "Opolskie (16)" = "16",
  "Podkarpackie (18)" = "18",
  "Podlaskie (20)" = "20",
  "Pomorskie (22)" = "22",
  "Śląskie (24)" = "24",
  "Świętokrzyskie (26)" = "26",
  "Warmińsko-mazurskie (28)" = "28",
  "Wielkopolskie (30)" = "30",
  "Zachodniopomorskie (32)" = "32"
)

normalize_teryt <- function(x) {
  x_chr <- trimws(as.character(x))
  num <- suppressWarnings(as.integer(x_chr))
  ifelse(is.na(num) | num < 2L | num > 32L, NA_character_, sprintf("%02d", num))
}

load_voivodeships <- function(path = voiv_path) {
  if (!file.exists(path)) return(NULL)
  obj <- tryCatch(readRDS(path), error = function(e) NULL)
  if (is.null(obj) || !inherits(obj, "sf") || nrow(obj) == 0) return(NULL)
  
  obj |>
    st_transform(4326) |>
    filter(!st_is_empty(geometry)) |>
    st_make_valid() |>
    select(-any_of(c("med_days", "n_rec"))) |>
    mutate(province_code = normalize_teryt(province_code)) |>
    filter(!is.na(province_code)) |>
    distinct(province_code, .keep_all = TRUE)
}

voiv_sf <- load_voivodeships()

load_cached_data <- function() {
  if (file.exists(cache_path)) {
    df <- readRDS(cache_path)
    if (nrow(df) > 0) {
      if (!"query_benefit" %in% names(df)) {
        df <- mutate(df, query_benefit = "kardiolog", .before = 1)
      }
      if ("province_code" %in% names(df)) {
        df <- mutate(df, province_code = normalize_teryt(province_code))
      }
      df <- flag_cross_benefit_records(df)
    }
    df
  } else {
    tibble(
      query_benefit = character(),
      province_code = character(),
      benefit = character(),
      provider = character(),
      place = character(),
      locality = character(),
      case = character(),
      awaiting = numeric(),
      waiting_days = numeric(),
      update_month = character(),
      latitude = numeric(),
      longitude = numeric()
    ) |>
      flag_cross_benefit_records()
  }
}

ui <- page_sidebar(
  title = "NFZ – Dostępność świadczeń i jakość danych (R Shiny)",
  tags$head(
    tags$style(HTML("
      .leaflet-control.legend {
        background: rgba(255, 255, 255, 0.96) !important;
        padding: 10px 12px !important;
        border-radius: 8px !important;
        box-shadow: 0 2px 10px rgba(15, 23, 42, 0.12) !important;
        border: 1px solid #e2e8f0 !important;
        color: #1e293b !important;
        min-width: 152px;
      }
      .leaflet-control.legend .legend-title {
        font-size: 12px;
        font-weight: 700;
        margin-bottom: 6px;
        white-space: nowrap;
      }
      .leaflet-control.legend i {
        border-radius: 2px;
        margin-right: 8px;
      }
      .leaflet-control.legend .leaflet-control-legend-na,
      .leaflet-control.legend div:has(> i) {
        clear: both;
        margin-top: 8px;
        padding-top: 6px;
        border-top: 1px solid #e2e8f0;
        white-space: nowrap;
        font-size: 12px;
        line-height: 1.3;
      }
    "))
  ),
  sidebar = sidebar(
    selectInput(
      "benefit_filter",
      "Specjalizacja (z cache)",
      choices = format_benefit_choices(default_benefits),
      selected = ""
    ),
    selectInput("province", "Województwo (TERYT)", choices = province_choices),
    selectInput("case", "Przypadek medyczny", choices = c("Stabilny (1)" = "1", "Pilny (2)" = "2")),
    textInput(
      "benefit_query",
      "Zapytanie do API (odświeżanie)",
      value = "",
      placeholder = "np. kardiolog, okulist"
    ),
    actionButton("refresh_api", "Odśwież wybraną (max 5 str.)", class = "btn-primary w-100"),
    tags$small(
      class = "text-muted mt-1 d-block",
      "Pełny zrzut wielu specjalizacji rób w konsoli przez update_nfz_cache_multi()."
    ),
    hr(),
    uiOutput("cache_info")
  ),
  navset_card_tab(
    nav_panel(
      "Kolejki i rozkład",
      layout_columns(
        value_box("Rekordy", textOutput("kpi_n")),
        value_box("Mediana dni oczekiwania", textOutput("kpi_med")),
        value_box("Suma oczekujących", textOutput("kpi_sum"))
      ),
      uiOutput("summary_note"),
      plotlyOutput("plot_prov", height = "480px")
    ),
    nav_panel(
      "Mapa placówek",
      layout_columns(
        col_widths = c(9, 3),
        uiOutput("map_coverage_note"),
        actionButton("reset_map_view", "Pokaż całą Polskę", class = "btn-outline-secondary btn-sm w-100 mt-1")
      ),
      leafletOutput("map_providers", height = "560px")
    ),
    nav_panel(
      "Jakość danych",
      uiOutput("quality_notes"),
      tableOutput("quality_tbl"),
      hr(),
      h5("Braki NA i puste napisy po kolumnach"),
      tableOutput("na_by_col_tbl"),
      hr(),
      h5("Przykładowe rekordy z rozjazdem profilu (query_profile_mismatch)"),
      DTOutput("mismatch_sample_tbl")
    ),
    nav_panel(
      "Eksplorator",
      DTOutput("tbl_data")
    ),
    nav_panel(
      "Metodologia",
      h4("Cel projektu"),
      p("Prototyp analityczny łączący pozyskiwanie danych z otwartego API NFZ (app-itl-api/queues), lokalny cache RDS, audyt kompletności i wizualizację przestrzenną."),
      h4("Kluczowe założenia techniczne i statystyczne"),
      tags$ul(
        tags$li(strong("Paginacja i limity API:"), " endpoint wymaga limitu 20 rekordów na stronę (wyższe wartości zwracają HTTP 400); pełny zrzut obejmuje oba tryby (case = 1 stabilny, case = 2 pilny)."),
        tags$li(strong("Dobór fraz i nakładanie:"), " wyszukiwarka po benefit bywa wrażliwa na odmianę (np. 'okulist' zamiast 'okulista') oraz łapie pokrewne świadczenia (np. 'rehabilitacja kardiologiczna' pod zapytaniem 'kardiolog'). Takie przypadki są flagowane w module walidacji, a nie usuwane."),
        tags$li(strong("Geografia:"), " kod województwa pochodzi z prefiksu TERYT (teryt-place / teryt-provider); granice województw wczytywane są z data/voivodeships.rds, a na mapie prezentowane są wyłącznie punkty z poprawnymi współrzędnymi w granicach Polski."),
        tags$li(strong("Interpretacja zer i braków:"), " NA w statistics$provider-data oznacza brak kompletnego sprawozdania, a 0 w awaiting/waiting_days nie zawsze jest równoznaczne z brakiem realnej kolejki."),
        tags$li(
          strong("Dobór miar rozkładu (mediana, średnia, IQR):"),
          " z powodu silnej prawoskośności i dużego udziału zer raportowych głównym wskaźnikiem pozostaje mediana z rozstępem ćwiartkowym (IQR: Q25–Q75). Średnia pełni rolę diagnostyczną — wyraźna przewaga średniej nad medianą sygnalizuje obecność długich kolejek w górnym ogonie rozkładu, których sama mediana nie ujawnia."
        ),
        tags$li(strong("Ograniczenia porównań:"), " surowe mediany z rekordów API nie są standaryzowane na liczbę ludności ani strukturę wieku świadczeniobiorców; część specjalizacji w cache pochodzi z próby stronicowanej (max_pages = 15).")
      )
    )
  )
)

server <- function(input, output, session) {
  data_r <- reactiveVal(load_cached_data())
  selected_map_prov <- reactiveVal(NULL)
  
  observe({
    df <- data_r()
    if (nrow(df) > 0 && "query_benefit" %in% names(df)) {
      choices <- format_benefit_choices(df$query_benefit)
      cur <- isolate(input$benefit_filter)
      updateSelectInput(
        session,
        "benefit_filter",
        choices = choices,
        selected = if (cur %in% choices) cur else ""
      )
    }
  })
  
  observeEvent(input$province, {
    prov <- normalize_teryt(input$province)
    selected_map_prov(if (is.na(prov)) NULL else prov)
  }, ignoreInit = TRUE)
  
  observeEvent(input$benefit_filter, {
    if (!nzchar(input$province)) selected_map_prov(NULL)
  }, ignoreInit = TRUE)
  
  observeEvent(input$case, {
    if (!nzchar(input$province)) selected_map_prov(NULL)
  }, ignoreInit = TRUE)
  
  observeEvent(input$refresh_api, {
    ben <- trimws(input$benefit_query)
    if (!nzchar(ben)) {
      showNotification("Podaj nazwę świadczenia do pobrania z API.", type = "warning")
      return()
    }
    showNotification("Pobieranie danych z API NFZ...", id = "fetch_msg", duration = NULL)
    res <- tryCatch(
      update_nfz_cache_multi(
        path = cache_path,
        benefits = ben,
        province = if (nzchar(input$province)) input$province else NULL,
        cases = as.integer(input$case),
        limit = 20,
        max_pages = 5,
        sleep_sec = 0.2,
        merge_existing = TRUE
      ),
      error = function(e) {
        showNotification(paste("Błąd API, używam cache:", e$message), type = "warning")
        load_cached_data()
      }
    )
    removeNotification(id = "fetch_msg")
    if (nrow(res) > 0 && "province_code" %in% names(res)) {
      res <- mutate(res, province_code = normalize_teryt(province_code))
    }
    res <- flag_cross_benefit_records(res)
    data_r(res)
  })
  
  filtered_r <- reactive({
    df <- data_r()
    if (nrow(df) == 0) return(df)
    if (!is.null(input$benefit_filter) && nzchar(input$benefit_filter) && "query_benefit" %in% names(df)) {
      df <- filter(df, query_benefit == input$benefit_filter)
    }
    if (nzchar(input$province)) {
      df <- filter(df, province_code == normalize_teryt(input$province))
    }
    if (!is.null(input$case) && nzchar(input$case)) {
      df <- filter(df, as.character(case) == as.character(input$case))
    }
    df
  })
  
  voiv_context_r <- reactive({
    df <- data_r()
    if (nrow(df) == 0) return(df)
    if (!is.null(input$benefit_filter) && nzchar(input$benefit_filter) && "query_benefit" %in% names(df)) {
      df <- filter(df, query_benefit == input$benefit_filter)
    }
    if (!is.null(input$case) && nzchar(input$case)) {
      df <- filter(df, as.character(case) == as.character(input$case))
    }
    df
  })
  
  output$cache_info <- renderUI({
    df <- data_r()
    ts <- attr(df, "fetched_at")
    months <- unique(na.omit(df$update_month))
    bens <- if ("query_benefit" %in% names(df)) sort(unique(na.omit(df$query_benefit))) else character()
    bens_disp <- if (length(bens)) {
      ifelse(!is.na(benefit_labels[bens]), unname(benefit_labels[bens]), bens)
    } else {
      character()
    }
    tagList(
      tags$small(
        if (is.null(ts)) "Brak lokalnego cache"
        else paste("Cache:", format(ts, "%Y-%m-%d %H:%M"))
      ),
      tags$br(),
      tags$small(paste("Specjalizacje:", if (length(bens_disp)) paste(bens_disp, collapse = ", ") else "brak")),
      tags$br(),
      tags$small(paste("Okres sprawozdawczy:", if (length(months)) paste(months, collapse = ", ") else "brak"))
    )
  })
  
  output$kpi_n <- renderText(nrow(filtered_r()))
  output$kpi_med <- renderText({
    x <- filtered_r()$waiting_days
    if (length(x) == 0 || all(is.na(x))) "brak" else round(median(x, na.rm = TRUE), 1)
  })
  output$kpi_sum <- renderText(sum(filtered_r()$awaiting, na.rm = TRUE))
  
  output$summary_note <- renderUI({
    df <- filtered_r()
    if (nrow(df) == 0) return(NULL)
    
    x <- df$waiting_days
    x_ok <- x[!is.na(x)]
    pct_zero <- round(mean(x == 0, na.rm = TRUE) * 100, 1)
    pct_na <- round(mean(is.na(x)) * 100, 1)
    
    stats_txt <- if (length(x_ok) == 0) {
      "Rozkład waiting_days: brak danych liczbowych."
    } else {
      med <- round(median(x_ok), 1)
      avg <- round(mean(x_ok), 1)
      q25 <- round(unname(quantile(x_ok, 0.25)), 1)
      q75 <- round(unname(quantile(x_ok, 0.75)), 1)
      sprintf(
        "Rozkład waiting_days: mediana: %s dni, średnia: %s dni, IQR: %s–%s dni.",
        med, avg, q25, q75
      )
    }
    
    tags$div(
      class = "alert alert-light border small mb-3",
      stats_txt,
      tags$br(),
      sprintf("Kontekst jakościowy: %.1f%% rekordów ma waiting_days = 0, %.1f%% to braki NA.", pct_zero, pct_na)
    )
  })
  
  output$plot_prov <- renderPlotly({
    df <- filtered_r() |> filter(!is.na(province_code), !is.na(waiting_days))
    validate(need(nrow(df) > 0, "Brak danych liczbowych dla wybranych filtrów."))
    
    agg <- df |>
      mutate(province_code = normalize_teryt(province_code)) |>
      filter(!is.na(province_code)) |>
      group_by(province_code) |>
      summarise(
        med_days = median(waiting_days, na.rm = TRUE),
        mean_days = mean(waiting_days, na.rm = TRUE),
        n_rec = n(),
        .groups = "drop"
      ) |>
      arrange(med_days) |>
      mutate(
        voiv_name = coalesce(unname(province_names[province_code]), paste("TERYT", province_code)),
        voiv_label = paste0(voiv_name, " (", province_code, ")")
      )
    
    plot_ly(
      data = agg,
      x = ~med_days,
      y = ~factor(voiv_label, levels = voiv_label),
      type = "bar",
      orientation = "h",
      text = ~paste0("n=", n_rec),
      textposition = "inside",
      customdata = ~round(mean_days, 1),
      hovertemplate = "%{y}<br>Mediana: %{x} dni<br>Średnia: %{customdata} dni<br>%{text}<extra></extra>"
    ) |>
      layout(
        xaxis = list(title = "Mediana czasu oczekiwania (dni)"),
        yaxis = list(
          title = "Województwo",
          tickmode = "array",
          tickvals = agg$voiv_label,
          ticktext = agg$voiv_label,
          automargin = TRUE
        ),
        margin = list(l = 180, r = 20, t = 20, b = 50)
      )
  })
  
  map_df_r <- reactive({
    voiv_context_r() |>
      filter(
        !is.na(latitude), !is.na(longitude),
        latitude >= 48.5, latitude <= 55.2,
        longitude >= 14.0, longitude <= 24.5
      )
  })
  
  output$map_coverage_note <- renderUI({
    active_prov <- selected_map_prov()
    base_df <- map_df_r()
    total_n <- nrow(voiv_context_r())
    mapped_n <- nrow(base_df)
    dropped_n <- max(0L, total_n - mapped_n)
    
    mode_txt <- if (is.null(active_prov)) {
      "Widok krajowy: kliknij kółko z liczbą przypadków lub województwo, aby rozbić placówki."
    } else {
      paste0("Widok województwa TERYT ", active_prov, ": kliknij klaster lub punkt, aby zobaczyć szczegóły.")
    }
    
    voiv_note <- if (is.null(voiv_sf)) " Brak pliku data/voivodeships.rds." else ""
    tags$div(
      class = "alert alert-light border small mb-2",
      sprintf("Na mapie: %d z %d rekordów (pominięto %d bez współrzędnych). %s%s", mapped_n, total_n, dropped_n, mode_txt, voiv_note)
    )
  })
  
  output$map_providers <- renderLeaflet({
    df <- map_df_r()
    validate(need(nrow(df) > 0, "Brak placówek z poprawnymi współrzędnymi dla wybranych filtrów."))
    
    active_prov <- selected_map_prov()
    pal_pts <- colorNumeric(palette = "YlOrRd", domain = df$waiting_days, na.color = "#808080")
    
    m <- leaflet(df) |>
      addMapPane("voiv_pane", zIndex = 410) |>
      addMapPane("label_pane", zIndex = 415) |>
      addMapPane("pts_pane", zIndex = 430) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas)
    
    voiv_plot <- NULL
    if (!is.null(voiv_sf) && nrow(voiv_sf) > 0) {
      prov_stats <- df |>
        filter(!is.na(province_code)) |>
        group_by(province_code) |>
        summarise(
          med_days = if (all(is.na(waiting_days))) NA_real_ else median(waiting_days, na.rm = TRUE),
          n_rec = n(),
          .groups = "drop"
        )
      
      voiv_plot <- voiv_sf |>
        left_join(prov_stats, by = "province_code") |>
        mutate(n_rec = coalesce(n_rec, 0L))
      
      pal_voiv <- colorNumeric(palette = "Blues", domain = voiv_plot$med_days, na.color = "#f1f5f9")
      centers <- suppressWarnings(st_point_on_surface(voiv_plot))
      coords <- st_coordinates(centers)
      voiv_plot$lng_c <- coords[, 1]
      voiv_plot$lat_c <- coords[, 2]
      
      m <- m |>
        addPolygons(
          data = voiv_plot,
          layerId = ~province_code,
          options = pathOptions(pane = "voiv_pane"),
          fillColor = ~pal_voiv(med_days),
          fillOpacity = ~ifelse(!is.null(active_prov) & province_code == active_prov, 0.35, 0.20),
          color = ~ifelse(!is.null(active_prov) & province_code == active_prov, "#0f172a", "#334155"),
          weight = ~ifelse(!is.null(active_prov) & province_code == active_prov, 3.0, 1.5),
          opacity = 0.9,
          highlightOptions = highlightOptions(weight = 3, color = "#0f172a", bringToFront = FALSE),
          label = ~paste0(
            voiv_name, " (", province_code, "): ",
            ifelse(n_rec == 0 | is.na(med_days), "brak danych", paste0("mediana ", round(med_days, 1), " dni, n=", n_rec))
          )
        ) |>
        addLabelOnlyMarkers(
          lng = voiv_plot$lng_c,
          lat = voiv_plot$lat_c,
          label = voiv_plot$voiv_name,
          options = markerOptions(pane = "label_pane", interactive = FALSE),
          labelOptions = labelOptions(
            noHide = TRUE,
            direction = "center",
            textOnly = TRUE,
            style = list(
              "color" = "#1e293b",
              "font-size" = "11px",
              "font-weight" = "700",
              "text-shadow" = "0 0 3px #ffffff",
              "pointer-events" = "none"
            )
          )
        )
    }
    
    if (is.null(active_prov) && !is.null(voiv_plot)) {
      dots_df <- voiv_plot |>
        st_drop_geometry() |>
        filter(n_rec > 0)
      
      if (nrow(dots_df) > 0) {
        m <- m |>
          addCircleMarkers(
            data = dots_df,
            lng = ~lng_c,
            lat = ~lat_c,
            layerId = ~paste0("prov_dot_", province_code),
            options = pathOptions(pane = "pts_pane"),
            radius = ~pmin(26, pmax(14, sqrt(n_rec) * 1.6)),
            color = ~pal_pts(med_days),
            fillColor = ~pal_pts(med_days),
            fillOpacity = 0.88,
            stroke = TRUE,
            weight = 2,
            label = ~paste0(voiv_name, ": ", n_rec, " przypadków (kliknij, aby rozbić)")
          ) |>
          addLabelOnlyMarkers(
            lng = dots_df$lng_c,
            lat = dots_df$lat_c,
            label = as.character(dots_df$n_rec),
            options = markerOptions(pane = "label_pane", interactive = FALSE),
            labelOptions = labelOptions(
              noHide = TRUE,
              direction = "center",
              textOnly = TRUE,
              style = list(
                "color" = "#0f172a",
                "font-size" = "12px",
                "font-weight" = "800",
                "text-shadow" = "0 0 3px #ffffff",
                "pointer-events" = "none"
              )
            )
          )
      }
    } else {
      prov_pts <- if (!is.null(active_prov)) {
        filter(df, province_code == active_prov)
      } else {
        df
      }
      
      m <- m |>
        addCircleMarkers(
          data = prov_pts,
          lng = ~longitude,
          lat = ~latitude,
          options = pathOptions(pane = "pts_pane"),
          radius = ~pmin(12, pmax(5, sqrt(coalesce(awaiting, 0)) / 2 + 4)),
          color = ~pal_pts(waiting_days),
          fillOpacity = 0.9,
          stroke = TRUE,
          weight = 1.2,
          clusterOptions = markerClusterOptions(
            zoomToBoundsOnClick = TRUE,
            spiderfyOnMaxZoom = TRUE,
            maxClusterRadius = 35,
            disableClusteringAtZoom = 10
          ),
          popup = ~paste0(
            "<b>", coalesce(provider, "brak nazwy"), "</b><br/>",
            coalesce(locality, "brak miejscowości"), " (TERYT ", coalesce(province_code, "?"), ")<br/>",
            "Specjalizacja: ", coalesce(query_benefit, "-"), "<br/>",
            "Świadczenie: ", coalesce(benefit, "-"), "<br/>",
            "Czas oczekiwania: <b>", ifelse(is.na(waiting_days), "brak", paste(waiting_days, "dni")), "</b><br/>",
            "Oczekujący: ", ifelse(is.na(awaiting), "brak", awaiting),
            ifelse(
              coalesce(query_profile_mismatch, FALSE),
              paste0("<br/><span style='color:#b45309;'><b>Uwaga:</b> profil ", coalesce(benefit_profile, "?"), "</span>"),
              ""
            ),
            ifelse(
              coalesce(has_multi_benefit_overlap, FALSE),
              paste0("<br/><span style='color:#475569;'>Wspólne zapytania: ", coalesce(matched_queries, "-"), "</span>"),
              ""
            )
          )
        )
    }
    
    m |>
      addLegend(
        position = "bottomright",
        pal = pal_pts,
        values = ~waiting_days,
        title = "Dni oczekiwania",
        opacity = 0.95,
        na.label = "Brak danych",
        labFormat = labelFormat(digits = 0)
      )
  })
  
  zoom_to_province <- function(code) {
    code <- normalize_teryt(code)
    if (is.na(code) || is.null(voiv_sf)) return()
    selected_map_prov(code)
    updateSelectInput(session, "province", selected = code)
    
    target <- filter(voiv_sf, province_code == code)
    if (nrow(target) > 0) {
      bb <- as.list(st_bbox(target))
      leafletProxy("map_providers") |>
        fitBounds(bb$xmin, bb$ymin, bb$xmax, bb$ymax)
    }
  }
  
  observeEvent(input$map_providers_shape_click, {
    click <- input$map_providers_shape_click
    if (!is.null(click$id)) zoom_to_province(click$id)
  })
  
  observeEvent(input$map_providers_marker_click, {
    clk <- input$map_providers_marker_click
    if (!is.null(clk$id) && startsWith(clk$id, "prov_dot_")) {
      zoom_to_province(sub("^prov_dot_", "", clk$id))
    }
  })
  
  observeEvent(input$reset_map_view, {
    selected_map_prov(NULL)
    updateSelectInput(session, "province", selected = "")
    leafletProxy("map_providers") |>
      fitBounds(14.0, 49.0, 24.2, 54.9)
  })
  
  output$quality_notes <- renderUI({
    df <- filtered_r()
    if (nrow(df) == 0) {
      return(tags$div(class = "alert alert-light border small mb-3", "Brak danych dla wybranych filtrów."))
    }
    
    n_tot <- nrow(df)
    n_zero <- if ("is_zero_report" %in% names(df)) sum(df$is_zero_report, na.rm = TRUE) else 0L
    n_ov <- if ("has_multi_benefit_overlap" %in% names(df)) sum(df$has_multi_benefit_overlap, na.rm = TRUE) else 0L
    n_mis <- if ("query_profile_mismatch" %in% names(df)) sum(df$query_profile_mismatch, na.rm = TRUE) else 0L
    
    txt_cols <- intersect(c("benefit", "provider", "place", "locality", "update_month"), names(df))
    n_empty_txt <- if (length(txt_cols) > 0) {
      sum(vapply(df[txt_cols], function(col) {
        sum(!is.na(col) & trimws(as.character(col)) == "")
      }, integer(1)))
    } else {
      0L
    }
    
    tags$div(
      class = "alert alert-light border small mb-3",
      tags$strong("Interpretacja audytu jakościowego: "),
      sprintf(
        "zera raportowe (waiting_days = 0 i awaiting = 0): %d (%.1f%%); nakładanie międzyfrazowe: %d (%.1f%%); rozjazd profilu zapytania: %d (%.1f%%); puste ciągi znaków (poza NA): %d.",
        n_zero, n_zero / n_tot * 100,
        n_ov, n_ov / n_tot * 100,
        n_mis, n_mis / n_tot * 100,
        n_empty_txt
      ),
      tags$br(),
      tags$ul(
        class = "mb-0 mt-1",
        tags$li(tags$code("braki_na"), " / ", tags$code("pct_na"), " – braki formalne NA w kolumnie (0 NA nie wyklucza zer technicznych ani błędów merytorycznych)."),
        tags$li(tags$code("puste_napisy"), " – niepuste obiekty z ciągiem '' po przycięciu spacji (niewidoczne dla is.na())."),
        tags$li(tags$code("n_zero_reports"), " – rekordy z jednoczesnym zerem dni oczekiwania i liczby oczekujących (wymagają ostrożnej interpretacji)."),
        tags$li(tags$code("n_multi_benefit_overlap"), " – ten sam rekord złapany pod >= 2 frazami ", tags$code("query_benefit"), " (flagowany, nie usuwany z cache)."),
        tags$li(tags$code("n_profile_mismatch"), " – rozjazd między frazą zapytania a oficjalnym profilem świadczenia (np. rehabilitacja kardiologiczna pod zapytaniem 'kardiolog').")
      )
    )
  })
  
  output$quality_tbl <- renderTable(audit_nfz_data(filtered_r()))
  
  output$na_by_col_tbl <- renderTable({
    df <- filtered_r()
    n_tot <- nrow(df)
    if (n_tot == 0) {
      return(tibble(kolumna = character(), braki_na = integer(), pct_na = numeric(), puste_napisy = integer()))
    }
    braki_na <- as.integer(vapply(df, function(col) sum(is.na(col)), integer(1)))
    tibble(
      kolumna = names(df),
      braki_na = braki_na,
      pct_na = round(braki_na / n_tot * 100, 1),
      puste_napisy = as.integer(vapply(df, function(col) {
        if (is.character(col) || is.factor(col)) sum(!is.na(col) & trimws(as.character(col)) == "") else 0L
      }, integer(1)))
    )
  })
  
  output$mismatch_sample_tbl <- renderDT({
    df <- filtered_r()
    if (nrow(df) == 0 || !"query_profile_mismatch" %in% names(df)) {
      return(datatable(tibble(info = "Brak danych"), options = list(dom = "t")))
    }
    sample_df <- df |>
      filter(coalesce(query_profile_mismatch, FALSE)) |>
      select(any_of(c(
        "query_benefit", "benefit_profile", "benefit", "provider",
        "province_code", "waiting_days", "awaiting", "matched_queries"
      ))) |>
      head(25)
    
    datatable(sample_df, options = list(pageLength = 5, scrollX = TRUE))
  })
  
  output$tbl_data <- renderDT(filtered_r(), options = list(pageLength = 10, scrollX = TRUE))
}

shinyApp(ui, server)