# ---------------------------------------------------------------------------
# Where Does Great Coffee Come From?
# R Shiny dashboard
#
# Data:  Coffee Quality Institute reviews, 2010-2018 (Volpatto, 2019, Kaggle),
#        cleaned by pipeline/prep_coffee.R -> app/data/coffee_clean.csv
# Audience: everyday coffee drinkers with no specialist knowledge, curious
#           which countries grow the best coffee and why.
# Run:   shiny::runApp("app")
# ---------------------------------------------------------------------------

library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggiraph)
library(scales)

# ---- Data -----------------------------------------------------------------
coffee <- read.csv(if (file.exists("data/coffee_clean.csv")) "data/coffee_clean.csv" else "coffee_clean.csv",
                   stringsAsFactors = FALSE) |>
  mutate(
    prep = case_when(
      process == "Washed"  ~ "Washed",
      process == "Natural" ~ "Dried in fruit",
      TRUE                 ~ "Other"
    ),
    height = case_when(
      is.na(altitude)  ~ "Not recorded",
      altitude < 1000  ~ "Low",
      altitude < 1500  ~ "Medium",
      TRUE             ~ "High"
    )
  )

attrs <- c(aroma = "Aroma", flavor = "Flavor", aftertaste = "Aftertaste",
           acidity = "Acidity", body = "Body", balance = "Balance")

prep_choices <- c("Washed (clean)"          = "Washed",
                  "Dried in fruit (fruity)" = "Dried in fruit",
                  "Other"                   = "Other")
height_choices <- c("Low (<1,000 m)"         = "Low",
                    "Medium (1,000–1,500 m)" = "Medium",
                    "High (1,500 m+)"        = "High",
                    "Not recorded"           = "Not recorded")
height_labels <- c(Low = "Low\n<1,000 m", Medium = "Medium\n1,000–1,500 m",
                   High = "High\n1,500 m+")

countries_by_n    <- names(sort(table(coffee$country), decreasing = TRUE))
default_countries <- c("Ethiopia", "Kenya", "Colombia", "Brazil", "Mexico")
MIN_SAMPLES <- 10   # a country needs this many samples to be ranked
YEARS <- range(coffee$year, na.rm = TRUE)

# ---- Palette and chart theme -------------------------------------------------
# Roastery look: espresso header and sidebar, cream page, caramel for the focus.
# Caramel (better / your picks) vs. slate blue (worse) is a colour-blind-safe pair,
# and every coloured value also carries a printed label.
espresso <- "#2B1B14"; roast <- "#3A271D"; crema <- "#E9C79A"
cream <- "#F6F0E8"; card_bg <- "#FFFDF9"; line_col <- "#E6DCCF"
ink <- "#2B1B14"; ink2 <- "#5C4A3D"; muted <- "#8C7B6D"; grid_col <- "#EEE6DB"
caramel <- "#C47A35"; caramel_dk <- "#A85D1E"; slate <- "#3F6E8C"
latte <- "#EFE7DC"; bean_grey <- "#B9AC9C"

prep_colours <- c("Washed" = slate, "Dried in fruit" = caramel, "Other" = bean_grey)

# Chart font: Segoe UI on Windows; servers without it (e.g. shinyapps.io, Linux) get the first one installed
FONT <- local({
  have <- unique(systemfonts::system_fonts()$family)
  c(intersect(c("Segoe UI", "Liberation Sans", "DejaVu Sans", "Arial"), have), "sans")[1]
})

theme_dash <- function(base = 12) {
  theme_minimal(base_size = base, base_family = FONT) +
    theme(
      plot.background  = element_rect(fill = card_bg, colour = NA),
      panel.background = element_rect(fill = card_bg, colour = NA),
      panel.grid.major = element_line(colour = grid_col, linewidth = 0.3),
      panel.grid.minor = element_blank(),
      axis.text        = element_text(colour = ink2),
      axis.title       = element_text(colour = ink2, size = base - 1),
      legend.position  = "top",
      legend.justification = "left",
      legend.title     = element_blank(),
      legend.text      = element_text(colour = ink2),
      plot.margin      = margin(6, 12, 6, 6)
    )
}

gi <- function(p, w = 6.4, h = 4.4) {
  girafe(ggobj = p, width_svg = w, height_svg = h, bg = card_bg, options = list(
    opts_tooltip(css = paste0("background:", espresso, ";color:#fff;padding:6px 10px;border:1px solid ", crema, ";",
                              "border-radius:6px;font:13px 'Segoe UI',Arial,sans-serif;line-height:1.35;"),
                 opacity = 0.96, offx = 12, offy = 12),
    opts_hover(css = "opacity:0.75;cursor:pointer;"),
    opts_selection(type = "none"),
    opts_toolbar(saveaspng = FALSE),
    opts_sizing(rescale = TRUE)
  ))
}

fmt_diff <- function(x) {
  x <- round(x, 1)
  ifelse(x == 0, "0.0", sprintf("%+.1f", x))
}

# ---- UI building blocks -------------------------------------------------------
chart_card <- function(title_id, sub, plot_id, height, icon, ...) {
  card(full_screen = TRUE,
       card_header(div(class = "chart-title", textOutput(title_id, inline = TRUE)),
                   div(class = "chart-sub", bs_icon(icon), sub)),
       card_body(girafeOutput(plot_id, height = height), padding = c(4, 8, 4, 8)),
       if (length(list(...))) card_footer(class = "chart-toggles", ...))
}

intro <- function(icon, ...) div(class = "story-intro", bs_icon(icon, class = "intro-icon"), span(...))

kpi <- function(title, out, icon) value_box(span(bs_icon(icon, class = "kpi-icon"), title), out, max_height = "120px")

hint <- function(label, text) {
  tagList(label, " ", tooltip(bs_icon("info-circle", class = "hint"), text, placement = "right"))
}

score_scale <- div(class = "scale",
  div(style = paste0("background:", latte, ";"), tags$b("< 80"), "Ordinary"),
  div(style = "background:#E8C9A0;", tags$b("80–85"), "Very good"),
  div(style = paste0("background:", caramel_dk, ";color:#fff;"), tags$b("85+"), "Excellent"))

glossary <- tags$dl(class = "gloss",
  tags$dt("Aroma"),      tags$dd("Smell"),
  tags$dt("Flavor"),     tags$dd("Taste"),
  tags$dt("Aftertaste"), tags$dd("Taste that lingers"),
  tags$dt("Acidity"),    tags$dd("Bright, crisp tang, like an apple"),
  tags$dt("Body"),       tags$dd("Richness: skim milk vs. cream"),
  tags$dt("Balance"),    tags$dd("How well it all fits together"),
  tags$dt("Sample"),     tags$dd("One batch of beans from a farm, scored by certified tasters"))

# ---- UI -------------------------------------------------------------------
ui <- page_navbar(
  title = span(class = "brand",
               bs_icon("cup-hot-fill", class = "brand-icon"),
               span(class = "brand-text", "WHERE GREAT COFFEE COMES FROM",
                    span(class = "brand-sub", "Expert scores for 1,309 Arabica samples"))),
  window_title = "Where Does Great Coffee Come From?",
  theme = bs_theme(version = 5, bg = cream, fg = ink, primary = caramel_dk, secondary = line_col,
                   "card-bg" = card_bg, "card-border-color" = line_col, "navbar-bg" = espresso,
                   "link-color" = caramel_dk, "border-radius" = "0.6rem",
                   base_font = font_collection("Segoe UI", "Helvetica Neue", "Arial", "sans-serif")),
  fillable = FALSE,
  header = tags$style(HTML(paste0("
    .navbar{border-bottom:3px solid ", caramel, "}
    .brand{display:flex;align-items:center;gap:12px}
    .brand-icon{color:", crema, ";font-size:1.7rem}
    .brand-text{font-weight:800;letter-spacing:.06em;color:#fff;font-size:1.02rem;line-height:1.1}
    .brand-sub{display:block;font-weight:400;letter-spacing:0;color:", crema, ";font-size:.8rem}
    .navbar .nav-link{text-transform:uppercase;letter-spacing:.05em;font-size:.82rem;font-weight:600;color:#CDBBA8}
    .navbar .nav-link.active,.navbar .nav-link:hover{color:#fff}
    .navbar .nav-link.active{box-shadow:inset 0 -3px 0 ", crema, "}
    .card{border-radius:10px;box-shadow:0 1px 2px rgba(43,27,20,.06)}
    .card-header{background:transparent;border-bottom:1px solid ", line_col, "}
    .card-footer{background:transparent;border-top:1px solid ", line_col, "}
    .chart-title{font-weight:700;font-size:1.02rem;color:", ink, ";line-height:1.3}
    .chart-sub{color:", muted, ";font-size:.76rem;margin-top:2px;text-transform:uppercase;letter-spacing:.04em}
    .chart-sub .bi{color:", caramel, ";margin-right:5px}
    .chart-toggles{display:flex;gap:24px;padding:6px 14px 0}
    .chart-toggles .form-check-label{font-size:.85rem;color:", ink2, "}
    .story-intro{display:flex;align-items:center;gap:10px;background:", card_bg, ";border:1px solid ", line_col, ";
                 border-left:4px solid ", caramel, ";padding:10px 14px;margin:4px 0 14px;border-radius:8px;font-size:.95rem;color:", ink2, "}
    .story-intro strong{color:", ink, "}
    .intro-icon{color:", caramel, ";font-size:1.25rem;flex:none}
    .bslib-value-box{background:", card_bg, " !important;border:1px solid ", line_col, "}
    .bslib-value-box .value-box-title{font-size:.78rem;color:", muted, ";text-transform:uppercase;letter-spacing:.04em}
    .bslib-value-box .value-box-value{font-size:1.6rem;color:", caramel_dk, ";font-weight:700}
    .kpi-icon{color:", caramel, ";margin-right:6px;font-size:1rem;vertical-align:-2px}
    .bslib-sidebar-layout>.sidebar{background:", roast, " !important;border-right:none;color:#E8DCCF}
    .sidebar-title{text-transform:uppercase;letter-spacing:.06em;font-size:.85rem;color:#fff}
    .sidebar .form-label,.sidebar .control-label{color:#fff;font-weight:600;font-size:.85rem}
    .sidebar .form-check-label,.sidebar .checkbox label{color:#E8DCCF}
    .sidebar .hint{color:", crema, ";font-size:.8rem;cursor:help}
    .sidebar .selectize-input{background:", espresso, " !important;border-color:#5A4334 !important;color:#E8DCCF !important}
    .sidebar .selectize-input .item{background:", caramel, " !important;color:#fff !important;border:none !important;border-radius:4px}
    .sidebar .selectize-input .item .remove{border-left-color:rgba(255,255,255,.4) !important;color:#fff !important}
    .sidebar .selectize-input input{color:#E8DCCF !important}
    .selectize-dropdown{color:", ink, "}
    .sidebar .form-check-input{background-color:", espresso, ";border-color:#7A6050}
    .sidebar .form-check-input:checked{background-color:", caramel, ";border-color:", caramel, "}
    .irs--shiny .irs-bar{background:", caramel, ";border-color:", caramel, "}
    .irs--shiny .irs-handle{border-color:", caramel, "}
    .irs--shiny .irs-from,.irs--shiny .irs-to,.irs--shiny .irs-single{background:", caramel, ";color:#fff}
    .irs--shiny .irs-line{background:#5A4334;border-color:#5A4334}
    .sidebar .irs--shiny .irs-grid-text,.sidebar .irs--shiny .irs-min,.sidebar .irs--shiny .irs-max{color:#B9A592;background:transparent}
    .btn-reset{background:", caramel, ";border-color:", caramel, ";color:#fff}
    .btn-reset:hover{background:", caramel_dk, ";border-color:", caramel_dk, ";color:#fff}
    .bslib-sidebar-layout>.collapse-toggle{color:#E8DCCF}
    .sidebar hr{border-color:#5A4334;opacity:1}
    .sidebar-note{color:#B9A592;font-size:.8rem}
    .sidebar-note strong{color:#E8DCCF}
    .scale{display:flex;gap:4px;margin:2px 0 2px}
    .scale div{flex:1;padding:7px 10px;border-radius:6px;font-size:.82rem;line-height:1.25;color:", ink, "}
    .scale b{display:block;font-size:.95rem}
    .gloss dt{font-weight:600;color:", ink, "} .gloss dd{margin-bottom:.45rem;color:", ink2, "}
    .about strong{color:", ink, "} .about{color:", ink2, "}
    #top_table table{font-size:.85rem}
    #top_table th{border-bottom:2px solid ", caramel, "}
    svg.ggiraph-svg text{font-family:'Segoe UI','Helvetica Neue',Arial,'DejaVu Sans',sans-serif !important}
  "))),

  sidebar = sidebar(
    width = 290,
    title = span(bs_icon("funnel"), " Filters"),
    selectizeInput("countries",
                   hint("Your countries", "Up to 8. Highlighted in the ranking, profiled under Taste profile."),
                   choices = countries_by_n, selected = default_countries, multiple = TRUE,
                   options = list(maxItems = 8, plugins = list("remove_button"))),
    checkboxGroupInput("prep", hint("Bean preparation", "Fruit washed off the bean, or dried on it."),
                       choices = prep_choices, selected = prep_choices),
    checkboxGroupInput("height", hint("Farm height", "Higher farms ripen beans more slowly."),
                       choices = height_choices, selected = height_choices),
    sliderInput("years", hint("Year tasted", "Year the sample was scored."),
                min = YEARS[1], max = YEARS[2], value = YEARS, sep = "", step = 1),
    actionButton("reset", "Reset filters", icon = icon("rotate-left"), class = "btn-sm btn-reset"),
    hr(),
    div(class = "sidebar-note",
        p(strong("Score"), " = expert cupping score out of 100."),
        p("Countries need ", strong(paste(MIN_SAMPLES, "samples")), " to be ranked."))
  ),

  # ---- Tab 1: origins and altitude ----
  nav_panel(
    "Origin & altitude", icon = bs_icon("globe-americas"),
    intro("cup-hot", strong("Origin and altitude both go with better coffee."),
          " Tasters score each sample out of 100."),
    layout_column_wrap(
      width = 1/4, fill = FALSE,
      kpi("Samples", textOutput("kpi_n"), "box-seam"),
      kpi("Average score", textOutput("kpi_mean"), "speedometer2"),
      kpi("Excellent (85+)", textOutput("kpi_excellent"), "award"),
      kpi("Top country", textOutput("kpi_top"), "trophy")
    ),
    card(class = "mb-3", card_body(score_scale, padding = c(10, 14, 10, 14))),
    layout_columns(
      col_widths = c(6, 6),
      chart_card("t_rank", textOutput("rank_sub", inline = TRUE), "p_rank", "440px", "bar-chart-steps",
                 checkboxInput("show_all", "All countries", FALSE),
                 checkboxInput("show_range", "Show spread (middle 50%)", FALSE)),
      chart_card("t_alt", textOutput("alt_sub", inline = TRUE), "p_alt", "440px", "triangle",
                 checkboxInput("show_points", "Show every sample", FALSE))
    )
  ),

  # ---- Tab 2: taste profile ----
  nav_panel(
    "Taste profile", icon = bs_icon("droplet-half"),
    intro("droplet-half", strong("What does each country's coffee taste like?"),
          " Each quality is scored out of 10; cells show the gap to the average sample."),
    layout_columns(
      col_widths = c(8, 4),
      layout_column_wrap(
        width = 1, fill = FALSE, heights_equal = "row",
        chart_card("t_prof", "Points above or below the average sample, by quality", "p_prof", "380px", "grid-3x3-gap"),
        chart_card("t_prep", "Average per quality (out of 10) · axis zoomed in to show small gaps", "p_prep", "300px", "droplet")
      ),
      card(card_header(div(class = "chart-title", bs_icon("book", class = "kpi-icon"), "Glossary")),
           card_body(glossary))
    )
  ),

  # ---- Tab 3: about the data ----
  nav_panel(
    "About the data", icon = bs_icon("info-circle"),
    layout_columns(
      col_widths = c(5, 7),
      card(card_header(div(class = "chart-title", bs_icon("database", class = "kpi-icon"), "Source and method")),
           div(class = "about", markdown("
**Data.** *Coffee Quality Database from CQI* (Volpatto, 2019, Kaggle): reviews published by the
Coffee Quality Institute, where certified tasters score samples on a 100-point scale.

**Cleaning.** The Kaggle file holds 1,339 samples. Removed the 28 Robusta samples (scored on a
different protocol), one sample scored 0 and one with no country, leaving **1,309 Arabica samples**
from 2010 to 2018. Altitudes outside 200–3,000 m (for example 190,164 m) were treated as entry errors
and set to missing; 272 samples have no farm height. Processing methods were grouped into washed,
dried in the fruit (natural) and other.

**Definitions.**
- *Score* = total cupping score out of 100 (below 80 ordinary, 80–85 very good, 85+ excellent).
- *Farm height* bands: low below 1,000 m, medium 1,000–1,500 m, high 1,500 m and above.
- Countries need at least 10 samples under the current filters to be ranked.

**Limitations.** Farms choose to submit samples, so this is not a random sample of the world's coffee.
Some countries have few samples. All patterns are associations, not proof of cause.
"))),
      card(card_header(div(class = "chart-title", bs_icon("star-fill", class = "kpi-icon"), "Highest-scoring samples in your selection"),
                       div(class = "chart-sub", "Top 15 by score; changes with the filters")),
           tableOutput("top_table"))
    )
  ),
  nav_spacer(),
  nav_item(tags$a(bs_icon("database"), "Data (Kaggle)",
                  href = "https://www.kaggle.com/datasets/volpatto/coffee-quality-database-from-cqi",
                  target = "_blank"))
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {

  observeEvent(input$reset, {
    updateSelectizeInput(session, "countries", selected = default_countries)
    updateCheckboxGroupInput(session, "prep", selected = unname(prep_choices))
    updateCheckboxGroupInput(session, "height", selected = unname(height_choices))
    updateSliderInput(session, "years", value = YEARS)
    updateCheckboxInput(session, "show_all", value = FALSE)
    updateCheckboxInput(session, "show_range", value = FALSE)
    updateCheckboxInput(session, "show_points", value = FALSE)
  })

  filtered <- reactive({
    coffee |>
      filter(prep %in% input$prep, height %in% input$height,
             year >= input$years[1], year <= input$years[2])
  })

  no_rows_msg <- "No samples match. Widen the filters or press Reset."

  # ---- KPIs
  output$kpi_n    <- renderText(comma(nrow(filtered())))
  output$kpi_mean <- renderText({
    d <- filtered(); if (!nrow(d)) "–" else sprintf("%.1f / 100", mean(d$total))
  })
  output$kpi_excellent <- renderText({
    d <- filtered(); if (!nrow(d)) return("–")
    sprintf("%s  (%d)", percent(mean(d$total >= 85), accuracy = 1), sum(d$total >= 85))
  })
  output$kpi_top <- renderText({
    r <- ranking(); if (!nrow(r)) return("–")
    sprintf("%s (%.1f)", r$country[1], r$mean[1])
  })

  # ---- Chart 1: country ranking
  ranking <- reactive({
    filtered() |>
      group_by(country) |>
      summarise(n = n(), mean = mean(total),
                q1 = quantile(total, 0.25), q3 = quantile(total, 0.75), .groups = "drop") |>
      filter(n >= MIN_SAMPLES) |>
      arrange(desc(mean))
  })

  rank_shown <- reactive({
    r <- ranking()
    if (!isTRUE(input$show_all)) r <- head(r, 10)
    r |> arrange(mean) |>
      mutate(country = factor(country, levels = country),
             picked  = factor(country %in% input$countries, levels = c(TRUE, FALSE)),
             tip = sprintf("<b>%s</b><br>Average: %.1f<br>Middle 50%%: %.1f – %.1f<br>Samples: %d",
                           country, mean, q1, q3, n))
  })

  output$t_rank <- renderText({
    r <- ranking(); d <- filtered()
    if (!nrow(r)) return("Too few samples to rank countries")
    sprintf("%s scores highest: %.1f (%s vs. average)", r$country[1], r$mean[1], fmt_diff(r$mean[1] - mean(d$total)))
  })
  output$rank_sub <- renderText(paste0(if (isTRUE(input$show_all)) "All countries" else "Top 10 countries",
                                       " by average score · your picks in caramel"))

  output$p_rank <- renderGirafe({
    validate(need(nrow(filtered()) > 0, no_rows_msg))
    r <- rank_shown()
    validate(need(nrow(r) > 0, "Too few samples to rank. Widen the filters."))
    overall <- mean(filtered()$total)
    rng <- isTRUE(input$show_range)
    lo <- floor(min(if (rng) r$q1 else r$mean, overall) - 0.5)
    hi <- ceiling(max(if (rng) r$q3 else r$mean) + 1)
    g <- ggplot(r, aes(y = country)) +
      geom_vline(xintercept = overall, colour = muted, linewidth = 0.4, linetype = "22") +
      annotate("text", x = overall, y = Inf, label = sprintf("average %.1f", overall),
               vjust = -0.6, colour = muted, size = 3.2, family = FONT)
    if (rng) g <- g + geom_segment_interactive(aes(x = q1, xend = q3, yend = country, colour = picked,
                                                   tooltip = tip, data_id = country),
                                               linewidth = 2.6, lineend = "round", alpha = 0.3)
    g <- g + geom_point_interactive(aes(x = mean, colour = picked, tooltip = tip, data_id = country), size = 3.8) +
      geom_text(aes(x = mean, label = sprintf("%.1f", mean)), vjust = -1, size = 3.2, colour = ink2, family = FONT) +
      scale_colour_manual(values = c(`TRUE` = caramel, `FALSE` = bean_grey), guide = "none") +
      scale_x_continuous(limits = c(lo, hi), breaks = pretty_breaks(6)) +
      coord_cartesian(clip = "off") +
      labs(x = "Average score (out of 100)", y = NULL) +
      theme_dash() +
      theme(panel.grid.major.y = element_blank(),
            axis.text.y = element_text(colour = ink, size = 11),
            plot.margin = margin(18, 12, 6, 6))
    gi(g, 6.4, 4.9)
  })

  # ---- Chart 2: farm height
  height_summary <- reactive({
    d <- filtered(); overall <- mean(d$total)
    d |>
      filter(height != "Not recorded") |>
      group_by(height) |>
      summarise(n = n(), mean = mean(total), .groups = "drop") |>
      mutate(diff = mean - overall,
             height = factor(height, levels = c("Low", "Medium", "High")),
             tip = sprintf("<b>%s farms</b><br>Average: %.1f<br>vs. average: %s<br>Samples: %d",
                           height, mean, fmt_diff(diff), n))
  })

  output$t_alt <- renderText({
    s <- height_summary()
    lo <- s[s$height == "Low", ]; hi <- s[s$height == "High", ]
    if (!nrow(lo) || !nrow(hi)) return("Tick Low and High farm heights to compare")
    gap <- hi$mean - lo$mean
    sprintf("High farms score %.1f points %s than low farms", abs(gap), if (gap >= 0) "higher" else "lower")
  })
  output$alt_sub <- renderText(if (isTRUE(input$show_points)) "One dot per sample · line = trend"
                               else "Points above or below the average sample")

  output$p_alt <- renderGirafe({
    validate(need(nrow(filtered()) > 0, no_rows_msg))
    if (isTRUE(input$show_points)) {
      d <- filtered() |> filter(!is.na(altitude)) |>
        mutate(prep = factor(prep, levels = names(prep_colours)),
               tip = sprintf("<b>%s</b><br>Height: %s m<br>Preparation: %s<br>Score: %.1f",
                             country, comma(altitude), prep, total))
      validate(need(nrow(d) > 2, "Too few samples with a recorded farm height."))
      g <- ggplot(d, aes(altitude, total)) +
        geom_point_interactive(aes(fill = prep, tooltip = tip), shape = 21, colour = card_bg,
                               stroke = 0.4, size = 2.2, alpha = 0.85) +
        geom_smooth(method = "loess", formula = y ~ x, se = TRUE, span = 0.8,
                    colour = espresso, fill = grid_col, linewidth = 0.8) +
        scale_fill_manual(values = prep_colours) +
        scale_x_continuous(labels = label_comma(suffix = " m")) +
        coord_cartesian(ylim = c(max(70, min(d$total)), NA)) +
        labs(x = "Farm height", y = "Score") +
        guides(fill = guide_legend(override.aes = list(size = 3.5, alpha = 1))) +
        theme_dash()
    } else {
      h <- height_summary()
      validate(need(nrow(h) > 0, "No samples with a recorded farm height under these filters."))
      lim <- max(0.5, max(abs(h$diff))) * 1.45
      g <- ggplot(h, aes(height, diff)) +
        geom_hline(yintercept = 0, colour = bean_grey, linewidth = 0.6) +
        geom_col_interactive(aes(fill = diff > 0, tooltip = tip, data_id = height), width = 0.55) +
        geom_text(aes(label = fmt_diff(diff), vjust = ifelse(diff >= 0, -0.5, 1.5)),
                  size = 4.6, fontface = "bold", colour = ink, family = FONT) +
        annotate("text", x = 0.45, y = 0, label = "average", hjust = 0, vjust = -0.5,
                 colour = muted, size = 3.2, family = FONT) +
        scale_fill_manual(values = c(`TRUE` = caramel, `FALSE` = slate), guide = "none") +
        scale_x_discrete(labels = height_labels, drop = FALSE) +
        scale_y_continuous(limits = c(-lim, lim), labels = function(x) fmt_diff(x)) +
        labs(x = NULL, y = "Points vs. average") +
        theme_dash() +
        theme(panel.grid.major.x = element_blank(),
              axis.text.x = element_text(colour = ink, size = 11, lineheight = 1.1))
    }
    gi(g, 6.4, 4.9)
  })

  # ---- Chart 3: taste profile
  profile <- reactive({
    d <- filtered()
    base <- d |> summarise(across(all_of(names(attrs)), mean)) |>
      pivot_longer(everything(), names_to = "attr", values_to = "overall")
    d |>
      filter(country %in% input$countries) |>
      group_by(country) |>
      summarise(n = n(), across(all_of(names(attrs)), mean), .groups = "drop") |>
      pivot_longer(all_of(names(attrs)), names_to = "attr", values_to = "score") |>
      left_join(base, by = "attr") |>
      mutate(diff = score - overall,
             attr = factor(attrs[attr], levels = attrs),
             country = factor(country, levels = rev(intersect(input$countries, unique(country)))),
             tip = sprintf("<b>%s · %s</b><br>Score: %.2f / 10<br>Average: %.2f<br>Difference: %+.2f<br>Samples: %d",
                           country, attr, score, overall, diff, n))
  })

  output$t_prof <- renderText({
    p <- profile(); if (!nrow(p)) return("Pick countries in the sidebar to compare their taste")
    s <- p |> group_by(country) |>
      summarise(avg = mean(diff), above = sum(diff > 0), .groups = "drop") |> arrange(desc(avg))
    txt <- sprintf("%s beats the average on %d of 6 qualities", s$country[1], s$above[1])
    if (nrow(s) > 1) txt <- sprintf("%s; %s is below it on %d of 6", txt, s$country[nrow(s)], 6 - s$above[nrow(s)])
    txt
  })

  output$p_prof <- renderGirafe({
    validate(need(length(input$countries) > 0, "Pick at least one country in the sidebar."))
    validate(need(nrow(filtered()) > 0, no_rows_msg))
    p <- profile()
    validate(need(nrow(p) > 0, "None of your countries have samples under these filters."))
    lim <- max(0.3, max(abs(p$diff)))
    g <- ggplot(p, aes(attr, country, fill = diff)) +
      geom_tile_interactive(aes(tooltip = tip, data_id = paste(country, attr)), colour = card_bg, linewidth = 2) +
      geom_text(aes(label = fmt_diff(diff), colour = abs(diff) > lim * 0.55),
                size = 4, fontface = "bold", family = FONT) +
      scale_fill_gradient2(low = slate, mid = latte, high = caramel_dk, midpoint = 0,
                           limits = c(-lim, lim), breaks = c(-lim, 0, lim),
                           labels = c("Worse", "Average", "Better"), name = NULL) +
      scale_colour_manual(values = c(`TRUE` = "#ffffff", `FALSE` = ink), guide = "none") +
      scale_x_discrete(position = "top") +
      labs(x = NULL, y = NULL) +
      guides(fill = guide_colourbar(barheight = unit(90, "pt"))) +
      theme_dash() +
      theme(panel.grid = element_blank(), legend.position = "right",
            legend.text = element_text(size = 9),
            axis.text.x = element_text(colour = ink, face = "bold", size = 11),
            axis.text.y = element_text(colour = ink, size = 11))
    gi(g, 7.6, 3.9)
  })

  # ---- Chart 4: washed vs. dried in fruit, per quality
  prep_profile <- reactive({
    filtered() |>
      filter(prep %in% c("Washed", "Dried in fruit")) |>
      group_by(prep) |>
      summarise(n = n(), across(all_of(names(attrs)), mean), .groups = "drop") |>
      pivot_longer(all_of(names(attrs)), names_to = "attr", values_to = "score") |>
      mutate(attr = factor(attrs[attr], levels = rev(attrs)),
             prep = factor(prep, levels = c("Washed", "Dried in fruit")),
             tip = sprintf("<b>%s · %s</b><br>Average: %.2f / 10<br>Samples: %d", prep, attr, score, n))
  })

  output$t_prep <- renderText({
    p <- prep_profile()
    if (length(unique(p$prep)) < 2) return("Tick Washed and Dried in fruit to compare them")
    w <- p |> select(attr, prep, score) |> pivot_wider(names_from = prep, values_from = score)
    k <- sum(w$`Dried in fruit` > w$Washed)
    gap <- max(abs(w$`Dried in fruit` - w$Washed))
    if (k >= 4) sprintf("Dried-in-fruit coffee scores higher on %d of 6 qualities, by up to %.2f points", k, gap)
    else if (k <= 2) sprintf("Washed coffee scores higher on %d of 6 qualities, by up to %.2f points", 6 - k, gap)
    else "Washed and dried-in-fruit coffee split the six qualities evenly"
  })

  output$p_prep <- renderGirafe({
    p <- prep_profile()
    validate(need(length(unique(p$prep)) == 2, "Tick both Washed and Dried in fruit under Bean preparation."))
    w <- p |> select(attr, prep, score) |> pivot_wider(names_from = prep, values_from = score)
    g <- ggplot(p, aes(score, attr)) +
      geom_segment(data = w, aes(x = Washed, xend = `Dried in fruit`, y = attr, yend = attr),
                   inherit.aes = FALSE, colour = line_col, linewidth = 2.4) +
      geom_point_interactive(aes(colour = prep, tooltip = tip, data_id = paste(prep, attr)), size = 4) +
      scale_colour_manual(values = prep_colours[c("Washed", "Dried in fruit")]) +
      scale_x_continuous(labels = label_number(accuracy = 0.01), expand = expansion(mult = 0.15)) +
      labs(x = "Average score (out of 10)", y = NULL) +
      theme_dash() +
      theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = ink, size = 11))
    gi(g, 7.6, 3.1)
  })

  # ---- About tab: top samples
  output$top_table <- renderTable({
    filtered() |>
      arrange(desc(total)) |>
      head(15) |>
      transmute(Country = country,
                Region = tools::toTitleCase(ifelse(is.na(region), "", region)),
                Variety = ifelse(is.na(variety), "", variety),
                Preparation = prep,
                Year = as.character(year),
                Score = sprintf("%.1f", total))
  }, striped = TRUE, hover = TRUE, spacing = "s", width = "100%")
}

shinyApp(ui, server)
