# =============================================================================
# utils_panorama.R
# Mapa da Segregação — Panorama da Segregação no Censo 2022
#
# Functions only. Nothing in this file reads data, draws or saves anything when
# it is sourced: the report (reports/panorama_01.Rmd) and the press script
# (src/comms.R) call these functions.
#
# Sections (RStudio outline: Ctrl+Shift+O)
#   0. Configuration
#   1. Visual identity: palettes, number formats, theme and small style helpers
#   2. Data loading (parquet or cache -> tibble; nested geometry -> sf)
#   3. Indicators and decompositions (pure functions: data in, data out)
#   4. Assembling the analysis data (one list, `pd`, used by every figure)
#   5. Plot building blocks shared by several figures
#   6. Figures of the Panorama (one function per figure; each takes `pd`)
#   7. Tables from municipal and metro indicators (one function per table)
#   8. Tracts and neighbourhoods (bairros, districts, RAs) — press tables
#   9. Figures for the press (reuse the building blocks of section 5)
#  10. Export (saving figures and tables, registries, run)
#
# Conventions
#   - Comments are in English; every label shown in figures and tables is in
#     Portuguese.
#   - Figure and table functions never read global data: everything comes from
#     their arguments (`pd`, a tract table, an area table).
#   - Settings live in mds_config(); change them with
#     options(mds.config = list(out_dir = ..., include_titles = FALSE, ...)).
#   - Indicator conventions (see the project's decisions file):
#       D  multigroup Dissimilarity, five groups (branca, preta, parda, amarela,
#          indígena) — used for every ranking;
#       H  multigroup Theil, five groups — used for the metro decomposition;
#       V  Razão de Variância = iso_pp_pp - exp_branca_pp (total convention);
#       tract values in segregbr are CONTRIBUTIONS to the city index (they sum
#       to the city value), not local indices.
#
# Packages: dplyr, tidyr, purrr, forcats, stringr, ggplot2, scales, sf, ggtext,
# patchwork, readr, ggrepel, here; optional: arrow, ragg, svglite, writexl.
# =============================================================================


# 0. Configuration -------------------------------------------------------------

#' Settings used by every function. Defaults can be overridden for a session
#' with options(mds.config = list(...)); only the names given are replaced.
#' Paths are built with here::here(), i.e. relative to the project root.
mds_config <- function() {
  defaults <- list(
    data_dir        = here::here("data", "3_gold"),          # folder with the segregbr gold files
    gold_file       = "sf_segregation_indices_all_years.parquet", # segregbr gold table (all years)
    year            = 2022,                                  # census year of the Panorama
    munic_file      = "munic.parquet",                       # optional: old extract of the municipal "Total" rows
    metro_file      = "metro.parquet",                       # optional: old extract of the metro "Total" rows
    cache_dir       = here::here("data", "cache"),           # CSV/GeoJSON fallback without {arrow}
    out_dir         = here::here("outputs", "panorama_01"),  # output folder
    base_family     = "Lato",                                # body font (must be installed)
    title_family    = "Montserrat",                          # title font (must be installed)
    include_titles  = TRUE,                                  # FALSE = no title/subtitle in images
    min_pop_city    = 1e5,                                   # municipal filter (100k or more)
    min_pop_metro   = 1e6,                                   # "large metro" filter (1 million or more)
    min_pop_small_metro = 1e5,                               # † = metro below this population
    indig_threshold = 0.10,                                  # ‡ = metro with a municipality >= 10% indigenous
    png_dpi         = 450                                    # high enough for Google Docs / print
  )
  utils::modifyList(defaults, getOption("mds.config", list()))
}


# 1. Visual identity -----------------------------------------------------------

## 1.1 Colours -----------------------------------------------------------------

# Colours taken from the Mapa da Segregação dashboard.
mds_colors <- function() list(
  green_dark  = "#092A0C",  # app background / titles
  bg          = "#FFFFFF",  # plot background (white)
  cream       = "#F2E8CB",  # app cards colour, used for soft accents
  band        = "#F4F4F2",  # light background bands
  outline     = "#1A1A1A",  # thin dark outline around bars and points
  grid        = "#E3E3E0",  # grid lines
  text        = "#092A0C",  # main text
  text_muted  = "#55604F",  # subtitles, axis text
  neutral     = "#B8B09A",  # neutral marks (e.g. flagged cases)
  highlight   = "#092A0C"   # highlighted mark outline
)

# Race/colour categories (dashboard palette). "Outros" groups amarelos + indígenas
# when a chart only distinguishes negros x brancos.
race_colors <- function() c(
  "Negros"    = "#DF5B6C",
  "Brancos"   = "#E8C895",
  "Amarelos"  = "#5D9DE8",
  "Indígenas" = "#9B55B6",
  "Outros"    = "#CFC8B2"
)

# Text colour to use on top of each race colour (the beige needs dark text).
race_text <- function() c(
  "Negros" = "white", "Brancos" = mds_colors()$green_dark,
  "Amarelos" = "white", "Indígenas" = "white", "Outros" = mds_colors()$green_dark
)

# Sequential ramps: share of negros (light -> dashboard red -> dark red) and
# segregation indices (cream -> dark dashboard green).
ramp_negros <- function() c("#F7EFE3", "#F2C3B9", "#E98B90", "#DF5B6C", "#A8344A", "#5E1426")
ramp_segreg <- function() c("#F1EDD3", "#C9D9AE", "#8DB98A", "#4E8B5E", "#215C33", "#092A0C")

# Thin dark outline for every bar (raises contrast, especially for the beige "Brancos").
bar_line <- function() 0.3
# Thicker outline for highlighted bars (Salvador, dormitory towns).
bar_line_highlight <- function() 0.9

source_text <- function() "Fonte: Mapa da Segregação, a partir do Censo Demográfico 2022 (IBGE), setores censitários."
indig_note <- function() "‡ (em cinza) RMs com ao menos um município em que 10% ou mais dos moradores se autodeclaram indígenas."


## 1.2 Number formats (Brazilian) ----------------------------------------------

#' Number with a decimal comma and a thousands dot, e.g. 1.234,56.
num_br  <- function(x, digits = 2) formatC(x, format = "f", digits = digits, decimal.mark = ",", big.mark = ".")
#' Share as a percentage with a decimal comma, e.g. 0.553 -> "55%".
pct_br  <- function(x, digits = 0) paste0(num_br(100 * x, digits), "%")
#' Axis labeller for shares (0.25 -> "25%").
lab_pct <- function(x) label_percent(accuracy = 1, decimal.mark = ",", suffix = "%")(x)
#' Axis labeller factory for plain numbers with a decimal comma.
lab_num <- function(digits = 2) function(x) num_br(x, digits)


## 1.3 Theme -------------------------------------------------------------------

#' Theme for all Mapa da Segregação charts.
#' @param base_size Base font size in points.
#' @param base_family Font family.
#' @param grid Which major grid lines to draw: "x", "y", "xy" or "none".
theme_mapa_da_segregacao <- function(base_size = 11,
                                     base_family = mds_config()$base_family,
                                     grid = "x") {
  t <- theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.background  = element_rect(fill = mds_colors()$bg, colour = NA),
      panel.background = element_rect(fill = mds_colors()$bg, colour = NA),
      panel.grid       = element_blank(),
      text             = element_text(colour = mds_colors()$text),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.title    = element_text(family = mds_config()$title_family, face = "bold", size = rel(1.22), colour = mds_colors()$green_dark,
                                   hjust = 0, margin = margin(b = 5), lineheight = 1.1),
      plot.subtitle = element_text(size = rel(0.95), colour = mds_colors()$text_muted, hjust = 0,
                                   margin = margin(b = 10), lineheight = 1.15),
      plot.caption  = element_text(size = rel(0.72), colour = mds_colors()$text_muted, hjust = 0,
                                   margin = margin(t = 10), lineheight = 1.1),
      axis.title    = element_text(size = rel(0.85), colour = mds_colors()$text_muted),
      axis.text     = element_text(size = rel(0.85), colour = mds_colors()$text_muted),
      axis.text.y   = element_text(colour = mds_colors()$text),
      axis.ticks    = element_blank(),
      strip.text    = element_text(family = mds_config()$title_family, face = "bold", hjust = 0, size = rel(0.95), colour = mds_colors()$green_dark,
                                   margin = margin(b = 6)),
      legend.position      = "top",
      legend.justification = "left",
      legend.title  = element_text(size = rel(0.85), colour = mds_colors()$text_muted),
      legend.text   = element_text(size = rel(0.85)),
      legend.key.size = unit(0.9, "lines"),
      legend.margin = margin(0, 0, 0, 0),
      plot.margin   = margin(14, 16, 10, 14)
    )
  grid_line <- element_line(colour = mds_colors()$grid, linewidth = 0.35)
  if (grepl("x", grid)) t <- t + theme(panel.grid.major.x = grid_line)
  if (grepl("y", grid)) t <- t + theme(panel.grid.major.y = grid_line)
  t
}

#' Theme variant for maps (no axes, no grid).
theme_mapa_da_segregacao_map <- function(...) {
  theme_mapa_da_segregacao(grid = "none", ...) +
    theme(axis.text = element_blank(), axis.text.x = element_blank(), axis.text.y = element_blank(),
          axis.title = element_blank(),
          legend.position = "bottom", legend.justification = "center")
}

#' Bold title-font heading for a sub-panel ("A. ...", "B. ...") of a composite figure.
#' Extra arguments go to element_text() (e.g. hjust).
theme_panel_title <- function(size = 0.95, ...) {
  theme(plot.title = element_text(family = mds_config()$title_family, face = "bold", size = rel(size), ...))
}


## 1.4 Titles and legends ------------------------------------------------------

#' Titles/subtitles that can be switched off globally (mds_config()$include_titles),
#' so the same figure works standalone (platform, social media) or inside the
#' report, where the Word caption already gives the title.
#' Long texts are wrapped to the given widths (characters); adjust per figure if needed.
labs_mds <- function(title = NULL, subtitle = NULL, caption = source_text(), ...,
                     title_width = 72, subtitle_width = 105, caption_width = 150) {
  wrap <- function(x, w) if (is.null(x)) NULL else str_wrap(x, width = w)
  if (!mds_config()$include_titles) { title <- NULL; subtitle <- NULL }
  # Montserrat is wide: titles wrap at ~85% of the nominal width.
  labs(title = wrap(title, round(title_width * 0.85)), subtitle = wrap(subtitle, subtitle_width),
       caption = wrap(caption, caption_width), ...)
}

#' Title and subtitle for a patchwork composite, also controlled by mds_config()$include_titles.
#' The title is wrapped at 80 characters; the subtitle only if subtitle_width is given.
annotation_mds <- function(title, subtitle, subtitle_width = NULL, plot_margin) {
  plot_annotation(
    title = if (mds_config()$include_titles) str_wrap(title, 80) else NULL,
    subtitle = if (mds_config()$include_titles) {
      if (is.null(subtitle_width)) subtitle else str_wrap(subtitle, subtitle_width)
    } else NULL,
    caption = source_text(),
    theme = theme_mapa_da_segregacao(grid = "none") + theme(plot.margin = plot_margin))
}

#' Legend below the chart, centred on the panel area (bars or map).
legend_bottom <- function() {
  theme(legend.position = "bottom", legend.justification = "center",
        legend.margin = margin(t = 4))
}

#' Legend above the chart, centred on the panel area.
legend_top <- function() {
  theme(legend.position = "top", legend.justification = "center",
        legend.margin = margin(b = 4))
}

#' Vertical legend inside the panel, bottom-right corner (rankings with a colour fill).
legend_inside_bottom_right <- function() {
  theme(legend.position = c(0.98, 0.04),  # (ggplot2 >= 3.5 also accepts legend.position.inside)
        legend.justification = c(1, 0), legend.direction = "vertical",
        legend.background = element_rect(fill = mds_colors()$bg, colour = NA))
}


## 1.5 Global defaults ---------------------------------------------------------

#' Set the default theme and text font for every plot, and warn about missing fonts.
apply_visual_identity <- function() {
  theme_set(theme_mapa_da_segregacao())
  update_geom_defaults("text", list(family = mds_config()$base_family, colour = mds_colors()$text))
  # Make sure the fonts are visible to the graphics devices (ragg/svglite use systemfonts).
  if (requireNamespace("systemfonts", quietly = TRUE)) {
    missing_fonts <- setdiff(c(mds_config()$base_family, mds_config()$title_family), systemfonts::system_fonts()$family)
    if (length(missing_fonts)) warning("Fonts not found (install them): ", paste(missing_fonts, collapse = ", "))
  }
}


# 2. Data loading --------------------------------------------------------------

# The parquet files were written from R with an sf object whose geometry is a
# nested list: municipality -> polygons -> rings -> points {x, y}. We read the
# attributes as a plain tibble and rebuild the geometry with sf.

#' Convert one ring (data frame/list with x and y, or list of points) to a
#' closed coordinate matrix.
ring_to_matrix <- function(ring) {
  if (is.data.frame(ring) || (is.list(ring) && !is.null(ring$x))) {
    m <- cbind(unlist(ring$x), unlist(ring$y))
  } else {
    m <- do.call(rbind, lapply(ring, function(p) c(p$x, p$y)))
  }
  if (!all(m[1, ] == m[nrow(m), ])) m <- rbind(m, m[1, ])
  m
}

#' Convert one nested geometry (polygons -> rings -> points) to an sf MULTIPOLYGON.
nested_to_multipolygon <- function(geom) {
  st_multipolygon(lapply(geom, function(poly) lapply(poly, ring_to_matrix)))
}

#' Read an indicator table from parquet with {arrow}.
read_indicators_parquet <- function(file, with_geometry) {
  tbl <- arrow::read_parquet(file, as_data_frame = FALSE)
  tbl$metadata$r <- NULL                                  # drop stored R/sf attributes
  cols  <- setdiff(names(tbl), "geometry")
  attrs <- tibble::as_tibble(as.data.frame(tbl$SelectColumns(match(cols, names(tbl)) - 1L)))
  if (!with_geometry) return(attrs)
  geom  <- as.vector(tbl$geometry)
  sfc   <- st_sfc(lapply(geom, nested_to_multipolygon), crs = 4674)
  st_sf(attrs, geometry = sfc)
}

#' Read an indicator table from the CSV/GeoJSON cache (same data, exported once
#' from the parquet files): cache/<name>_attrs.csv and cache/munic_geom.geojson.
read_indicators_cache <- function(name, with_geometry) {
  attrs <- read_csv(file.path(mds_config()$cache_dir, paste0(name, "_attrs.csv")), show_col_types = FALSE,
                    col_types = cols(code_muni = col_character(), code_tract = col_character(),
                                     code_state = col_character(), .default = col_guess()))
  if (!with_geometry) return(attrs)
  geo <- st_read(file.path(mds_config()$cache_dir, "munic_geom.geojson"), quiet = TRUE) |>
    mutate(code_muni = as.character(code_muni)) |>
    st_set_crs(4674)
  left_join(geo, attrs, by = "code_muni")
}

## 2.1 Reading the segregbr gold table ------------------------------------------

#' Path of the gold table (mds_config()$data_dir / gold_file).
gold_path <- function() file.path(mds_config()$data_dir, mds_config()$gold_file)

#' CRS stored by sfarrow in the "geo" metadata of the parquet file; SIRGAS 2000
#' (EPSG:4674, the geobr default) when it cannot be read.
gold_crs <- function(ds) {
  crs <- tryCatch({
    geo <- jsonlite::fromJSON(ds$schema$metadata$geo, simplifyVector = FALSE)
    st_crs(geo$columns[[geo$primary_column]]$crs)
  }, error = function(e) NA)
  if (is.na(crs)) st_crs(4674) else crs
}

#' Convert a WKB geometry column read by {arrow} (sfarrow writes WKB) into sfc.
#' Missing geometries become empty multipolygons, so the row is kept.
wkb_to_sfc <- function(x, crs) {
  x <- as.list(x)
  empty <- vapply(x, function(g) is.null(g) || length(g) == 0, logical(1))
  out <- rep(list(st_multipolygon()), length(x))
  if (any(!empty)) {
    out[!empty] <- st_as_sfc(structure(lapply(x[!empty], as.raw), class = "WKB"), EWKB = FALSE)
  }
  st_sfc(out, crs = crs)
}

#' Read rows of the segregbr gold table for one census year, filtering inside
#' {arrow} before loading (the file has every tract twice, for 2010 and 2022).
#' @param unit "muni" or "metro" (unit_type).
#' @param totals TRUE = only the "Total" rows (one per municipality or metro,
#'   i.e. the city/metro indices); FALSE = only the tract rows.
#' @param with_geometry TRUE = return sf (geometry decoded from WKB).
read_gold <- function(unit = c("muni", "metro"), totals = TRUE, with_geometry = FALSE,
                      file = gold_path(), year = mds_config()$year) {
  unit <- match.arg(unit)
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("{arrow} is needed to read ", file, ": renv::install('arrow').", call. = FALSE)
  }
  # dplyr:: is explicit so that {tidylog}, if attached, does not try to log
  # the arrow query (it only works on data frames).
  ds <- arrow::open_dataset(file)
  yr <- year
  q <- ds |> dplyr::filter(year == yr, unit_type == unit)
  q <- if (totals) dplyr::filter(q, code_tract == "Total") else dplyr::filter(q, code_tract != "Total")
  if (!with_geometry) q <- dplyr::select(q, -dplyr::any_of("geometry"))
  out <- tibble::as_tibble(dplyr::collect(q))
  if (with_geometry) {
    geom <- st_cast(wkb_to_sfc(out$geometry, gold_crs(ds)), "MULTIPOLYGON")
    out <- st_sf(select(out, -geometry), geometry = geom)
  }
  out
}

#' Read an indicator table ("munic" or "metro"): the "Total" rows of the gold
#' table for mds_config()$year. Two fallbacks, in this order: an old extract of
#' those rows (munic.parquet / metro.parquet, nested geometry) and the
#' CSV/GeoJSON cache. Stops with every path it looked for when nothing exists.
read_indicators <- function(name = c("munic", "metro"), with_geometry = FALSE) {
  name <- match.arg(name)
  cfg <- mds_config()
  unit <- if (name == "munic") "muni" else "metro"
  gold <- gold_path()
  extract <- file.path(cfg$data_dir, cfg[[paste0(name, "_file")]])
  cache <- file.path(cfg$cache_dir, paste0(name, "_attrs.csv"))
  
  if (file.exists(gold)) {
    message("Reading ", name, " indicators (", cfg$year, ") from ", gold)
    out <- read_gold(unit, totals = TRUE, with_geometry = with_geometry, file = gold)
  } else if (file.exists(extract)) {
    message("Reading ", name, " indicators from ", extract)
    stopifnot(requireNamespace("arrow", quietly = TRUE))
    out <- read_indicators_parquet(extract, with_geometry)
  } else if (file.exists(cache)) {
    message("Reading ", name, " indicators from the cache in ", cfg$cache_dir)
    out <- read_indicators_cache(name, with_geometry)
  } else {
    stop("Could not find the ", name, " indicators. Looked for:\n  ",
         paste(c(gold, extract, cache), collapse = "\n  "),
         "\nSet options(mds.config = list(data_dir = '<folder>', gold_file = '<file>')).", call. = FALSE)
  }
  
  # One row per unit: a duplicated "Total" row (as once found for Porto Velho)
  # would double-count it, so keep the first and say so.
  key <- if (name == "munic") "code_muni" else "name_metro"
  dups <- unique(out[[key]][duplicated(out[[key]])])
  if (length(dups) > 0) {
    warning("Duplicated ", name, " rows dropped: ", paste(dups, collapse = ", "), call. = FALSE)
    out <- out[!duplicated(out[[key]]), ]
  }
  if (nrow(out) == 0) stop("No ", name, " rows for year ", cfg$year, " in the input.", call. = FALSE)
  out
}

#' The 27 federative units: IBGE code, abbreviation, name and macro-region.
uf_table <- function() {
  tibble::tribble(
    ~code_state, ~abbrev_state, ~name_state,             ~name_region,
    "11", "RO", "Rondônia",             "Norte",
    "12", "AC", "Acre",                 "Norte",
    "13", "AM", "Amazonas",             "Norte",
    "14", "RR", "Roraima",              "Norte",
    "15", "PA", "Pará",                 "Norte",
    "16", "AP", "Amapá",                "Norte",
    "17", "TO", "Tocantins",            "Norte",
    "21", "MA", "Maranhão",             "Nordeste",
    "22", "PI", "Piauí",                "Nordeste",
    "23", "CE", "Ceará",                "Nordeste",
    "24", "RN", "Rio Grande do Norte",  "Nordeste",
    "25", "PB", "Paraíba",              "Nordeste",
    "26", "PE", "Pernambuco",           "Nordeste",
    "27", "AL", "Alagoas",              "Nordeste",
    "28", "SE", "Sergipe",              "Nordeste",
    "29", "BA", "Bahia",                "Nordeste",
    "31", "MG", "Minas Gerais",         "Sudeste",
    "32", "ES", "Espírito Santo",       "Sudeste",
    "33", "RJ", "Rio de Janeiro",       "Sudeste",
    "35", "SP", "São Paulo",            "Sudeste",
    "41", "PR", "Paraná",               "Sul",
    "42", "SC", "Santa Catarina",       "Sul",
    "43", "RS", "Rio Grande do Sul",    "Sul",
    "50", "MS", "Mato Grosso do Sul",   "Centro-Oeste",
    "51", "MT", "Mato Grosso",          "Centro-Oeste",
    "52", "GO", "Goiás",                "Centro-Oeste",
    "53", "DF", "Distrito Federal",     "Centro-Oeste"
  )
}

#' Fill state and region columns of the municipal table from the first two
#' digits of code_muni. The all-years gold file has no name_region/code_region
#' (main.R drops them), and on "Total" rows the geobr columns may be empty.
#' Existing state names are replaced by the IBGE table, so they are consistent.
add_state_region <- function(munic) {
  munic |>
    mutate(code_muni = as.character(code_muni), code_state = substr(code_muni, 1, 2)) |>
    select(-any_of(c("abbrev_state", "name_state", "name_region", "code_region"))) |>
    left_join(uf_table(), by = "code_state")
}

#' Drop columns that are entirely empty (tract-level fields not used here).
drop_empty <- function(df) select(df, where(~ !all(is.na(.x))))


# 3. Indicators and decompositions ---------------------------------------------

# Column names used throughout (as delivered by the segregbr tables):
#   n_total, n_branca, n_preta, n_parda, n_preta_ou_parda, n_amarela, n_indigena  counts
#   percent_*            shares of each group in the unit
#   iso_pp_pp            isolation of negros (share of negro neighbours of the typical negro)
#   exp_pp_branca        exposure of negros to brancos
#   exp_branca_pp        exposure of brancos to negros
#   iso_branca_branca    isolation of brancos
#   dissimilarity        multigroup D;  index_h  multigroup Theil H

#' Razão de Variância (V) = isolation of negros - exposure of brancos to negros.
#' NB: both terms use all five groups in the denominator (total convention).
add_variance_ratio <- function(df) mutate(df, V = iso_pp_pp - exp_branca_pp)

#' Population-weighted typical neighbourhoods of a set of municipalities, aggregated
#' by an optional grouping. Returns shares of negros and the neighbourhood of the
#' typical negro (viz_negro) and typical branco (viz_branco).
aggregate_neighbourhood <- function(munic, ...) {
  munic |>
    group_by(...) |>
    summarise(
      pct_negros = sum(n_preta_ou_parda) / sum(n_total),
      viz_negro  = sum(n_preta_ou_parda * iso_pp_pp) / sum(n_preta_ou_parda),
      viz_branco = sum(n_branca * exp_branca_pp) / sum(n_branca),
      .groups = "drop"
    )
}

#' National values (aggregated from municipal indices, weighted by group size).
national_indicators <- function(munic) {
  munic |>
    summarise(
      pct_negros  = sum(n_preta_ou_parda) / sum(n_total),
      pct_brancos = sum(n_branca) / sum(n_total),
      iso_pp      = sum(n_preta_ou_parda * iso_pp_pp) / sum(n_preta_ou_parda),
      exp_pp_br   = sum(n_preta_ou_parda * exp_pp_branca) / sum(n_preta_ou_parda),
      exp_br_pp   = sum(n_branca * exp_branca_pp) / sum(n_branca),
      iso_br      = sum(n_branca * iso_branca_branca) / sum(n_branca)
    ) |>
    mutate(V = iso_pp - exp_br_pp)
}

#' Between-unit V for a grouping (units treated as if they were "tracts").
v_between <- function(df, group) {
  X <- sum(df$n_preta_ou_parda); Y <- sum(df$n_branca)
  df |>
    group_by({{ group }}) |>
    summarise(x = sum(n_preta_ou_parda), y = sum(n_branca), t = sum(n_total), .groups = "drop") |>
    summarise(V = sum((x / X) * (x / t)) - sum((y / Y) * (x / t))) |>
    pull(V)
}

#' Nested decomposition of the national V: regions -> states -> municipalities -> tracts.
#' Returns the four parts, their shares, and the between-municipality V (v_muni).
decompose_v_national <- function(munic, national_V) {
  v_region <- v_between(munic, name_region)
  v_state  <- v_between(munic, abbrev_state)
  v_muni   <- v_between(munic, code_muni)
  parts <- tibble(
    level = c("Entre as cinco\ngrandes regiões", "Entre estados\nda mesma região",
              "Entre municípios\ndo mesmo estado", "Entre setores dentro\nde cada município"),
    value = c(v_region, v_state - v_region, v_muni - v_state, national_V - v_muni)
  ) |>
    mutate(share = value / national_V, level = fct_inorder(level))
  list(parts = parts, v_muni = v_muni)
}

#' Shannon entropy of the five race/colour groups (vectorised over rows).
entropy5 <- function(b, pt, pd, a, i) {
  tot <- b + pt + pd + a + i
  p <- cbind(b, pt, pd, a, i) / tot
  -rowSums(ifelse(p > 0, p * log(p), 0))
}

#' Exact decomposition of the multigroup Theil index (H) for each metro:
#' H_RM = (1 - sum_j w_j) + sum_j w_j H_j, with w_j = (T_j E_j) / (T E),
#' where E is the entropy of the five race/colour groups. The "core" is the most
#' populous municipality of the metro.
decompose_h_metro <- function(munic, metro) {
  h <- munic |>
    filter(!is.na(name_metro)) |>
    mutate(E_j = entropy5(n_branca, n_preta, n_parda, n_amarela, n_indigena),
           T_j = n_branca + n_preta + n_parda + n_amarela + n_indigena) |>
    group_by(name_metro) |>
    mutate(
      T_rm = sum(T_j),
      E_rm = entropy5(sum(n_branca), sum(n_preta), sum(n_parda), sum(n_amarela), sum(n_indigena)),
      w_j  = T_j * E_j / (T_rm * E_rm),
      is_core = n_total == max(n_total)
    ) |>
    summarise(
      core_name  = name_muni[is_core][1],
      core_pop   = n_total[is_core][1] / sum(n_total),
      core_w     = sum(w_j[is_core]),
      core_H     = index_h[is_core][1],
      within_core   = sum((w_j * index_h)[is_core]),
      within_others = sum((w_j * index_h)[!is_core]),
      others_w      = sum(w_j[!is_core]),
      others_H      = ifelse(sum(w_j[!is_core]) > 0, sum((w_j * index_h)[!is_core]) / sum(w_j[!is_core]), NA_real_),
      between       = 1 - sum(w_j),
      n_munis       = n(),
      .groups = "drop"
    ) |>
    mutate(H_rebuilt = within_core + within_others + between) |>
    left_join(metro |> select(name_metro, index_h, n_total, flag_indig, metro_label, abbrev_state), by = "name_metro") |>
    mutate(across(c(within_core, within_others, between), ~ .x / H_rebuilt, .names = "share_{.col}"))
  # Sanity check: the rebuilt H must match the published metro H.
  stopifnot(max(abs(h$H_rebuilt - h$index_h)) < 1e-3)
  h
}

#' Metro table enriched with region, flags (‡ indigenous presence, † small metro),
#' ranks of D, H and V, and a short label without the "RM " prefix.
enrich_metro <- function(metro, munic, state_region) {
  # ‡ Indigenous presence: metro with at least one municipality where >= 10% of
  # residents self-identify as indigenous (Censo 2022 self-declaration).
  indig_flag <- munic |>
    filter(!is.na(name_metro)) |>
    group_by(name_metro) |>
    summarise(max_indig = max(percent_indigena), n_munis = n(), .groups = "drop")
  metro |>
    left_join(state_region, by = "abbrev_state") |>   # the metro table only has the state
    left_join(indig_flag, by = "name_metro") |>
    mutate(
      flag_indig = max_indig >= mds_config()$indig_threshold,
      flag_small = n_total < mds_config()$min_pop_small_metro,
      rank_D = min_rank(desc(dissimilarity)),
      rank_H = min_rank(desc(index_h)),
      rank_V = min_rank(desc(V)),
      metro_label = str_remove(name_metro, "^RM ") |> str_replace(" E ", " e ")
    )
}

#' Municipalities with 100k+ inhabitants (319) and their ranks.
select_cities <- function(munic) {
  munic |>
    filter(n_total >= mds_config()$min_pop_city) |>
    mutate(rank_D = min_rank(desc(dissimilarity)),
           rank_H = min_rank(desc(index_h)),
           rank_V = min_rank(desc(V)),
           city_label = paste0(name_muni, " (", abbrev_state, ")"))
}

#' Share of municipalities and of population in each V class ("duas camadas").
summarise_v_classes <- function(munic) {
  munic |>
    mutate(cls = cut(V, c(-Inf, 0.03, 0.05, 0.10, Inf), right = FALSE,
                     labels = c("Abaixo de 0,03", "0,03 a 0,05", "0,05 a 0,10", "0,10 ou mais"))) |>
    group_by(cls) |>
    summarise(n = n(), pop = sum(n_total), .groups = "drop") |>
    mutate(Municípios = n / sum(n), População = pop / sum(pop))
}

#' Population-weighted V by municipal size class.
summarise_v_by_size <- function(munic) {
  munic |>
    mutate(size = cut(n_total, c(0, 2e4, 1e5, 5e5, 1e6, Inf), right = FALSE,
                      labels = c("Até 20 mil", "20 a 100 mil", "100 a 500 mil", "500 mil a 1 milhão", "Mais de 1 milhão"))) |>
    group_by(size) |>
    summarise(n = n(), V = weighted.mean(V, n_total), .groups = "drop")
}

#' V by geographic scale: Brazil (between regions/states/municipalities vs within
#' municipalities) and the six large metros with the highest V (between vs within
#' municipalities of the metro).
decompose_v_scales <- function(munic, metro, national_V, v_muni) {
  top <- metro |> filter(n_total >= mds_config()$min_pop_metro) |> slice_max(V, n = 6)
  rm_rows <- top |>
    mutate(between = map_dbl(name_metro, \(m) v_between(filter(munic, name_metro == m), code_muni)),
           place = paste0("RM ", metro_label, " (", abbrev_state, ")"))
  bind_rows(
    tibble(place = "Brasil", part = c("Entre regiões, estados e municípios", "Dentro dos municípios"),
           value = c(v_muni, national_V - v_muni)),
    rm_rows |> transmute(place, `Entre municípios da RM` = between, `Dentro dos municípios` = V - between) |>
      pivot_longer(-place, names_to = "part", values_to = "value")
  ) |>
    mutate(part = factor(part, levels = c("Dentro dos municípios", "Entre municípios da RM",
                                          "Entre regiões, estados e municípios")),
           place = fct_rev(fct_inorder(place)))
}

#' Simplified municipal geometry (projected, lighter), state outlines and macro-regions.
build_map_layers <- function(munic_sf, state_region) {
  m <- munic_sf |>
    mutate(code_muni = as.character(code_muni)) |>
    select(code_muni, abbrev_state) |>
    st_make_valid() |>
    st_transform(5880) |>                       # SIRGAS 2000 / Brazil Polyconic
    st_simplify(dTolerance = 1500, preserveTopology = TRUE) |>
    st_make_valid()
  # Drop interior rings (tiny slivers left between simplified municipalities).
  drop_holes <- function(g) {
    polys <- if (inherits(g, "MULTIPOLYGON")) unclass(g) else list(unclass(g))
    st_multipolygon(lapply(polys, function(p) p[1]))
  }
  # Dissolve polygons by a grouping: union of slightly buffered shapes (robust to tiny
  # gaps/overlaps), shrunk back, without holes.
  dissolve <- function(x, group, fix_valid) {
    out <- x |> st_buffer(500) |> group_by({{ group }}) |> summarise(.groups = "drop") |> st_buffer(-500)
    if (fix_valid) out <- st_make_valid(out)
    st_geometry(out) <- st_sfc(lapply(st_geometry(out), drop_holes), crs = st_crs(out))
    out
  }
  uf  <- dissolve(m, abbrev_state, fix_valid = TRUE)                                   # states
  reg <- dissolve(uf |> left_join(state_region, by = "abbrev_state"), name_region,     # macro-regions
                  fix_valid = FALSE)
  list(munis = m, states = uf, regions = reg)
}


# 4. Assembling the analysis data ----------------------------------------------

#' Load the indicator tables and compute every derived object used by the figures
#' and tables. Returns a named list (`pd`, "panorama data").
build_panorama_data <- function() {
  munic_sf <- read_indicators("munic", with_geometry = TRUE)
  munic_sf <- add_state_region(munic_sf)
  munic <- st_drop_geometry(munic_sf) |>
    drop_empty() |>
    add_variance_ratio()
  stopifnot("Municipalities without state: check code_muni" = !anyNA(munic$abbrev_state))
  metro <- read_indicators("metro") |> drop_empty() |> add_variance_ratio()
  
  state_region <- munic |> distinct(abbrev_state, name_region)
  metro    <- enrich_metro(metro, munic, state_region)
  national <- national_indicators(munic)
  v_nat    <- decompose_v_national(munic, national$V)
  
  list(
    munic        = munic,
    munic_sf     = munic_sf,
    metro        = metro,
    cities       = select_cities(munic),
    state_region = state_region,
    national     = national,
    v_decomp     = v_nat$parts,
    v_muni       = v_nat$v_muni,
    regions      = aggregate_neighbourhood(munic, name_region),
    h_decomp     = decompose_h_metro(munic, metro),
    v_classes    = summarise_v_classes(munic),
    v_by_size    = summarise_v_by_size(munic),
    v_scales     = decompose_v_scales(munic, metro, national$V, v_nat$v_muni),
    map_layers   = build_map_layers(munic_sf, state_region)
  )
}


# 5. Plot building blocks ------------------------------------------------------

## 5.1 Labels ------------------------------------------------------------------

#' "Name (UF)", with " ‡" appended where flag is TRUE.
label_place <- function(name, uf, flag = FALSE) {
  paste0(name, " (", uf, ")", ifelse(flag, " ‡", ""))
}

#' Reorder a factor within facets (same idea as tidytext::reorder_within, without the dependency).
tidytext_reorder <- function(x, by, within) {
  key <- paste(x, within, sep = "___")
  factor(key, levels = unique(key[order(within, by)]))
}


## 5.2 Layers and scales -------------------------------------------------------

#' Bars with the thin dark outline used in every chart.
geom_col_outlined <- function(..., linewidth = bar_line()) {
  geom_col(..., colour = mds_colors()$outline, linewidth = linewidth)
}

#' Value labels just to the right of horizontal bars.
geom_bar_value <- function(mapping, nudge_x = 0.004, colour = mds_colors()$text_muted, ...) {
  geom_text(mapping, hjust = 0, nudge_x = nudge_x, size = 3, family = mds_config()$base_family,
            colour = colour, ...)
}

#' Stepped fill for the share of negros, with a vertical legend (rankings).
scale_fill_negros_vertical <- function(name) {
  scale_fill_stepsn(colours = ramp_negros(), breaks = seq(0.3, 0.8, 0.1), limits = c(0.2, 0.9), labels = lab_pct,
                    name = name,
                    guide = guide_coloursteps(barwidth = unit(0.7, "lines"), barheight = unit(9, "lines"),
                                              title.position = "top", even.steps = TRUE))
}

#' Horizontal stepped colour bar used under the maps.
guide_steps_horizontal <- function(barwidth, ...) {
  guide_coloursteps(barwidth = unit(barwidth, "lines"), barheight = unit(0.55, "lines"),
                    title.position = "top", ..., even.steps = TRUE)
}


## 5.3 Typical neighbourhood (stacked bars) ------------------------------------

#' Long table with the "typical neighbourhood" of each group for one place:
#' rows = composition / negro típico / branco típico; categories = Negros,
#' Brancos, Outros (remainder). Expects columns pct_negros, pct_brancos,
#' iso_pp, exp_pp_br, exp_br_pp, iso_br, plus a 'place' label.
neighbourhood_long <- function(df) {
  rows <- c(comp = "Composição",
            neg  = "Vizinhança da\npessoa negra típica",
            bra  = "Vizinhança da\npessoa branca típica")
  df |>
    transmute(place,
              comp_Negros = pct_negros, comp_Brancos = pct_brancos,
              neg_Negros  = iso_pp,     neg_Brancos  = exp_pp_br,
              bra_Negros  = exp_br_pp,  bra_Brancos  = iso_br) |>
    pivot_longer(-place, names_to = c("row", "group"), names_sep = "_", values_to = "share") |>
    pivot_wider(names_from = group, values_from = share) |>
    mutate(Outros = pmax(0, 1 - Negros - Brancos)) |>
    pivot_longer(c(Negros, Brancos, Outros), names_to = "group", values_to = "share") |>
    mutate(row   = factor(rows[row], levels = rev(rows)),
           group = factor(group, levels = c("Negros", "Brancos", "Outros")))
}

#' Inputs for neighbourhood_long() from rows of a municipal or metro table.
neighbourhood_from_row <- function(df, label_col) {
  df |> transmute(place = {{ label_col }},
                  pct_negros = percent_preta_ou_parda, pct_brancos = percent_branca,
                  iso_pp = iso_pp_pp, exp_pp_br = exp_pp_branca,
                  exp_br_pp = exp_branca_pp, iso_br = iso_branca_branca)
}

#' Typical-neighbourhood stacked bars (used for Brasil, Salvador and the city cases).
plot_neighbourhood <- function(long, ncol = 2, composition_label = "Composição") {
  long <- long |>
    mutate(row = fct_relabel(row, ~ str_replace(.x, "^Composição$", composition_label)),
           label = ifelse(share >= 0.09 & group != "Outros", pct_br(share), ""))
  ggplot(long, aes(x = share, y = row, fill = fct_rev(group))) +
    geom_col(width = 0.68, colour = mds_colors()$outline, linewidth = bar_line()) +
    geom_text(aes(label = label, colour = fct_rev(group)),
              position = position_stack(vjust = 0.5), size = 3.4, fontface = "bold",
              family = mds_config()$base_family, show.legend = FALSE) +
    facet_wrap(~ place, ncol = ncol) +
    scale_fill_manual(values = race_colors(), breaks = c("Negros", "Brancos", "Outros"),
                      labels = c("Pretos e pardos", "Brancos", "Outros (amarelos e indígenas)"), name = NULL) +
    scale_colour_manual(values = race_text()) +
    scale_x_continuous(labels = lab_pct, expand = c(0, 0), breaks = seq(0, 1, 0.25)) +
    labs(x = NULL, y = NULL) +
    theme(panel.spacing.x = unit(1.6, "lines"), panel.spacing.y = unit(1.2, "lines")) +
    legend_top()
}


## 5.4 Rankings and municipal maps ---------------------------------------------

#' Horizontal ranking of D: one bar per place with its value and position.
#' `d` needs columns dissimilarity, lab (ordered factor) and value_lab.
#' `fill` is either a constant colour or an aes() mapping (then add a fill scale).
plot_ranking_D <- function(d, fill, x_max) {
  bars <- if (inherits(fill, "uneval")) {
    geom_col(fill, width = 0.72, colour = mds_colors()$outline, linewidth = bar_line())
  } else {
    geom_col(fill = fill, width = 0.72, colour = mds_colors()$outline, linewidth = bar_line())
  }
  ggplot(d, aes(x = dissimilarity, y = lab)) +
    bars +
    geom_bar_value(aes(label = value_lab)) +
    scale_x_continuous(labels = lab_num(2), limits = c(0, x_max), breaks = seq(0, 0.3, 0.1), expand = c(0, 0))
}

#' Ranking whose bars are filled by the share of negros, with highlighted rows in
#' bold (thicker outline and markdown label). `d` needs lab (factor), lab_md,
#' highlight (logical) and percent_preta_ou_parda; `x` is the value column and
#' `nudge_x` the gap between bar and value label (in units of x).
plot_ranking_by_negros <- function(d, x, label, legend_name, nudge_x) {
  ggplot(d, aes(x = {{ x }}, y = lab)) +
    geom_col(aes(fill = percent_preta_ou_parda, linewidth = highlight), colour = mds_colors()$outline, width = 0.72) +
    scale_linewidth_manual(values = c(`FALSE` = bar_line(), `TRUE` = bar_line_highlight()), guide = "none") +
    geom_bar_value(aes(label = {{ label }}, fontface = ifelse(highlight, "bold", "plain")),
                   nudge_x = nudge_x, colour = mds_colors()$text) +
    scale_y_discrete(labels = setNames(d$lab_md, d$lab)) +
    scale_fill_negros_vertical(legend_name)
}

#' One municipal choropleth (stepped scale) with state borders on top.
plot_municipal_map <- function(m, states, var, colours, breaks, limits, labels, title, legend) {
  ggplot(m) +
    geom_sf(aes(fill = {{ var }}, colour = {{ var }}), linewidth = 0.05) +
    geom_sf(data = states, fill = NA, colour = "white", linewidth = 0.3) +
    scale_fill_stepsn(colours = colours, breaks = breaks, labels = labels, name = legend,
                      limits = limits, na.value = "grey85", aesthetics = c("fill", "colour"),
                      oob = scales::squish,
                      guide = guide_steps_horizontal(14)) +
    labs(title = title) +
    theme_mapa_da_segregacao_map() +
    theme_panel_title(size = 1, hjust = 0) +
    theme(plot.margin = margin(4, 0, 4, 0))
}


# 6. Figures of the Panorama ---------------------------------------------------

## 6.1 Brasil ------------------------------------------------------------------

#' 01 — Map: composition and typical neighbourhoods by macro-region, with the
#' value printed on each region (no legend needed; colours follow the same scale).
fig_br_mapa_vizinhanca <- function(pd) {
  national <- pd$national
  panels <- c(pct_negros = paste0("Composição da população\nBrasil: ", pct_br(national$pct_negros), " negros"),
              viz_negro  = paste0("Vizinhança da pessoa negra típica\nBrasil: ", pct_br(national$iso_pp), " de vizinhos negros"),
              viz_branco = paste0("Vizinhança da pessoa branca típica\nBrasil: ", pct_br(national$exp_br_pp), " de vizinhos negros"))
  d <- pd$regions |>
    pivot_longer(c(pct_negros, viz_negro, viz_branco), names_to = "what", values_to = "value") |>
    mutate(what = factor(panels[what], levels = panels))
  regions_sf <- pd$map_layers$regions
  shapes <- regions_sf |> inner_join(d, by = "name_region", relationship = "one-to-many")
  # Label positions: a point inside each region, nudged for the Nordeste/Sudeste coast.
  nudge_x <- c(`Centro-Oeste` = 0, Nordeste = 150000, Norte = 0, Sudeste = 160000, Sul = 0)
  nudge_y <- c(`Centro-Oeste` = 0, Nordeste = 0, Norte = 0, Sudeste = -60000, Sul = 0)
  lab_pts <- regions_sf |> st_make_valid() |> st_point_on_surface() |>
    mutate(x = st_coordinates(geometry)[, 1], y = st_coordinates(geometry)[, 2]) |>
    st_drop_geometry() |>
    mutate(x = x + nudge_x[name_region], y = y + nudge_y[name_region])
  labs_df <- d |> left_join(lab_pts, by = "name_region") |>
    mutate(txt_col = ifelse(value >= 0.5, "white", mds_colors()$green_dark))
  ggplot(shapes) +
    geom_sf(aes(fill = value), colour = "white", linewidth = 0.5) +
    geom_text(data = labs_df, aes(x = x, y = y, label = pct_br(value), colour = txt_col),
              size = 4.6, fontface = "bold", family = mds_config()$title_family) +
    facet_wrap(~ what, nrow = 1) +
    scale_fill_stepsn(colours = ramp_negros(), breaks = seq(0.2, 0.8, 0.1), limits = c(0.1, 0.9), labels = lab_pct,
                      name = "% de pessoas negras (pretas e pardas)",
                      guide = guide_steps_horizontal(16, title.hjust = 0.5)) +
    scale_colour_identity() +
    labs_mds(title = "A pessoa negra vive em vizinhanças mais negras, e a branca, em vizinhanças mais brancas, do que a composição de cada região",
             subtitle = "Proporção de pessoas negras (pretas e pardas) na população de cada grande região e na vizinhança (setor censitário) da pessoa negra típica e da pessoa branca típica",
             title_width = 95, subtitle_width = 135) +
    theme_mapa_da_segregacao_map() +
    theme(strip.text = element_text(family = mds_config()$title_family, hjust = 0.5, face = "bold",
                                    size = rel(0.85), lineheight = 1.1),
          panel.spacing.x = unit(0, "lines"))
}

#' 02 — Typical neighbourhood in Brazil (stacked bars) with the V annotation.
fig_br_vizinhanca <- function(pd) {
  national <- pd$national
  long <- national |> mutate(place = "Brasil") |> neighbourhood_long()
  plot_neighbourhood(long, ncol = 1, composition_label = "Composição do Brasil\n(o esperado sem segregação)") +
    geom_vline(xintercept = national$pct_negros, linetype = "22", colour = mds_colors()$green_dark, linewidth = 0.5) +
    annotate("text", x = national$pct_negros + 0.006, y = 3.45, label = paste0(pct_br(national$pct_negros), " (esperado)"),
             hjust = 0, vjust = 0, size = 3.1, family = mds_config()$base_family, colour = mds_colors()$green_dark) +
    coord_cartesian(clip = "off") +
    labs_mds(title = paste0("Brancos e negros têm ", pct_br(national$V), " menos vizinhos do outro grupo do que teriam sem segregação"),
             subtitle = paste0("Razão de Variância (V) = ", pct_br(national$iso_pp), " − ", pct_br(national$exp_br_pp),
                               " = ", num_br(100 * national$V, 0), " pontos: a diferença entre a proporção de vizinhos negros da pessoa negra típica e da pessoa branca típica")) +
    theme(strip.text = element_blank())
}

#' 03 — Decomposition of the national V by nested geographic level (one 100% bar).
fig_br_decomposicao_V <- function(pd) {
  d <- pd$v_decomp |>
    mutate(xmax = cumsum(share), xmin = lag(xmax, default = 0), mid = (xmin + xmax) / 2,
           fill = rev(ramp_segreg()[3:6]),
           txt  = ifelse(row_number() <= 2, "white", mds_colors()$green_dark),
           # Alternate label heights so narrow segments do not overlap.
           y_line = ifelse(row_number() %% 2 == 0, -0.42, -0.08),
           y_lab  = ifelse(row_number() %% 2 == 0, -0.46, -0.12))
  ggplot(d) +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 1, fill = fill), colour = mds_colors()$outline, linewidth = bar_line()) +
    geom_text(aes(x = mid, y = 0.5, label = pct_br(share), colour = txt), size = 5, fontface = "bold",
              family = mds_config()$base_family) +
    geom_segment(aes(x = mid, xend = mid, y = 0, yend = y_line),
                 colour = mds_colors()$text_muted, linewidth = 0.3) +
    geom_text(aes(x = mid, y = y_lab, label = level), vjust = 1, size = 3.1,
              lineheight = 0.95, family = mds_config()$base_family, colour = mds_colors()$text) +
    scale_fill_identity() + scale_colour_identity() +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(limits = c(-0.9, 1), expand = c(0, 0)) +
    labs_mds(title = "Metade da distância entre as vizinhanças de brancos e negros vem da diferença entre as grandes regiões",
             subtitle = paste0("Decomposição da Razão de Variância nacional (V = ", num_br(pd$national$V, 3), ") por escala geográfica"),
             x = NULL, y = NULL) +
    theme_mapa_da_segregacao(grid = "none") +
    theme(axis.text = element_blank(), axis.text.y = element_blank())
}

#' 04 — Municipal maps side by side: share of negros and V within each municipality.
fig_br_mapas_composicao_V <- function(pd) {
  layers <- pd$map_layers
  m <- layers$munis |> left_join(pd$munic |> select(code_muni, percent_preta_ou_parda, V), by = "code_muni")
  a <- plot_municipal_map(m, layers$states, percent_preta_ou_parda, ramp_negros(), seq(0.2, 0.8, 0.1), c(0.1, 0.9), lab_pct,
                          "A. Composição racial", "% de pessoas negras (pretas e pardas)")
  b <- plot_municipal_map(m, layers$states, V, ramp_segreg(), c(0.02, 0.04, 0.06, 0.08, 0.12), c(0, 0.16), lab_num(2),
                          "B. Segregação dentro de cada município", "Razão de Variância (V)")
  (a | b) + plot_layout(widths = c(1, 1)) + annotation_mds(
    title = "A composição racial segue a geografia regional e a segregação é mais visível em torno de grandes cidades",
    subtitle = "Proporção de pessoas negras e Razão de Variância (V) dentro de cada município",
    plot_margin = margin(12, 6, 8, 6))
}

#' 05 — Two layers: municipalities vs population by V class (100% bars, with a
#' bracket over the high-V share), and V by city size.
fig_br_duas_camadas <- function(pd) {
  v_classes <- pd$v_classes
  lv <- levels(v_classes$cls)
  cls_fill <- setNames(ramp_segreg()[c(1, 3, 4, 6)], lv)
  cls_txt  <- setNames(c(mds_colors()$green_dark, mds_colors()$green_dark, "white", "white"), lv)
  n_munic_lab <- paste0("Municípios\n(", format(nrow(pd$munic), big.mark = ".", decimal.mark = ","), ")")
  d <- v_classes |>
    pivot_longer(c(Municípios, População), names_to = "base", values_to = "share") |>
    mutate(base = factor(base, levels = c("População", "Municípios"), labels = c("População", n_munic_lab)))
  # Bracket over the high-V share (V >= 0.05), drawn from the left edge.
  high <- d |>
    filter(cls %in% lv[3:4]) |>
    group_by(base) |>
    summarise(share = sum(share), .groups = "drop") |>
    mutate(y = as.numeric(base) + 0.40,
           lab = ifelse(base == "População",
                        paste0(pct_br(share), " da população vive nesses municípios"),
                        paste0(pct_br(share), " dos municípios têm V de 0,05 ou mais")))
  bracket <- function(x, xend, y, yend) {
    geom_segment(data = high, aes(x = {{ x }}, xend = {{ xend }}, y = {{ y }}, yend = {{ yend }}), inherit.aes = FALSE,
                 colour = mds_colors()$green_dark, linewidth = 0.5)
  }
  a <- ggplot(d, aes(x = share, y = base, fill = cls)) +
    geom_col(width = 0.56, colour = mds_colors()$outline, linewidth = bar_line()) +
    geom_text(aes(label = ifelse(share >= 0.05, pct_br(share), ""), colour = cls),
              position = position_stack(vjust = 0.5), size = 3.6, fontface = "bold", family = mds_config()$base_family) +
    bracket(0.002, share, y, y) +               # horizontal line
    bracket(share, share, y, y - 0.08) +        # right tick
    bracket(0.002, 0.002, y, y - 0.08) +        # left tick
    geom_text(data = high, aes(x = 0.004, y = y + 0.05, label = lab), inherit.aes = FALSE, hjust = 0, vjust = 0,
              size = 3.4, fontface = "bold", family = mds_config()$base_family, colour = mds_colors()$green_dark) +
    scale_fill_manual(values = cls_fill, name = "Razão de Variância (V) do município", breaks = rev(lv)) +
    scale_colour_manual(values = cls_txt, guide = "none") +
    scale_x_continuous(labels = lab_pct, expand = c(0, 0)) +
    scale_y_discrete(expand = expansion(add = c(0.45, 0.75))) +
    labs(title = "A. Municípios e população por faixa de V", x = NULL, y = NULL) +
    theme_mapa_da_segregacao(grid = "none") +
    legend_top() +
    theme_panel_title() +
    theme(axis.text.x = element_blank())
  b <- ggplot(pd$v_by_size, aes(x = V, y = fct_rev(size))) +
    geom_col(fill = ramp_segreg()[4], colour = mds_colors()$outline, linewidth = bar_line(), width = 0.62) +
    geom_text(aes(x = V + 0.003, label = num_br(V, 3)), hjust = 0, size = 3.3, family = mds_config()$base_family,
              colour = mds_colors()$text) +
    scale_x_continuous(labels = lab_num(2), limits = c(0, max(pd$v_by_size$V) * 1.18), expand = c(0, 0)) +
    labs(title = "B. V médio por porte do município", x = "Razão de Variância (V), média ponderada pela população", y = NULL) +
    theme_mapa_da_segregacao(grid = "x") +
    theme_panel_title()
  (a / b) + plot_layout(heights = c(1.35, 1.2)) + annotation_mds(
    title = "Um em cada quatro municípios tem segregação mais alta, e neles vive mais da metade da população",
    subtitle = "Municípios com Razão de Variância (V) de 0,05 ou mais, isto é, onde brancos e negros têm ao menos 5% menos vizinhos do outro grupo do que teriam sem segregação. Quanto maior o município, maior o V.",
    subtitle_width = 105,
    plot_margin = margin(12, 10, 8, 6))
}


## 6.2 Metropolitan regions ----------------------------------------------------

# Metros named in figure 07 (extremes and cases discussed in the text).
highlight_metros <- function() c("Vale do Mamanguape", "Serra Gaúcha", "Campinas", "Porto Alegre", "São Paulo",
                                 "Salvador", "Parnaíba", "Belém")

#' 06 — D ranking for metros with 1 million or more (‡ in grey).
fig_rm_ranking_D <- function(pd) {
  d <- pd$metro |>
    filter(n_total >= mds_config()$min_pop_metro) |>
    mutate(lab = label_place(metro_label, abbrev_state, flag_indig),
           lab = fct_reorder(lab, dissimilarity),
           value_lab = paste0(num_br(dissimilarity, 3), "  (", rank_D, "ª de 74)"))
  plot_ranking_D(d, fill = aes(fill = flag_indig), x_max = 0.36) +
    scale_fill_manual(values = c(`FALSE` = ramp_segreg()[5], `TRUE` = mds_colors()$neutral), guide = "none") +
    labs_mds(title = "As metrópoles do Sudeste e do Sul se destacam como as mais segregadas",
             subtitle = "Índice de Dissimilaridade (D) nas regiões metropolitanas com 1 milhão de habitantes ou mais. Entre parênteses, a posição entre as 74 RMs.",
             caption = paste(source_text(), indig_note()),
             x = "Índice de Dissimilaridade (D)", y = NULL) +
    theme_mapa_da_segregacao(grid = "x")
}

#' 07 — 74 metros by region (dot strip), with bands for the 20 most and 20 least segregated.
fig_rm_regioes_D <- function(pd) {
  metro <- pd$metro
  cut_top <- sort(metro$dissimilarity, decreasing = TRUE)[20]
  cut_bot <- sort(metro$dissimilarity)[20]
  region_order <- c("Sul", "Sudeste", "Centro-Oeste", "Norte", "Nordeste")
  d <- metro |>
    add_count(name_region, name = "n_reg") |>
    mutate(region_lab = paste0(name_region, " (", n_reg, " RMs)"),
           region_lab = factor(region_lab, levels = rev(unique(region_lab[order(match(name_region, region_order))]))))
  # Vertical jitter inside each region row (fixed seed for a reproducible layout).
  set.seed(2022)
  d <- d |> mutate(y_jit = as.numeric(region_lab) + runif(n(), -0.22, 0.22),
                   big_metro = factor(ifelse(n_total > 1e6, "Mais que 1 milhão de habitantes", "Até 1 milhão de habitantes"),
                                      levels = c("Até 1 milhão de habitantes", "Mais que 1 milhão de habitantes")))
  # Named metros; Nordeste labels (except Mamanguape) are pushed down to avoid the dense top.
  named <- filter(d, metro_label %in% highlight_metros())
  named_nudge_y <- ifelse(named$name_region == "Nordeste" & named$metro_label != "Vale do Mamanguape", -0.42, 0)
  xr <- c(0.12, 0.38)
  band_label <- function(x, label, colour) {
    annotate("text", x = x, y = 5.72, vjust = 0, label = label, hjust = 0.5, size = 3.3,
             fontface = "bold", colour = colour, family = mds_config()$base_family)
  }
  ggplot(d, aes(x = dissimilarity, y = y_jit)) +
    annotate("rect", xmin = cut_top, xmax = xr[2], ymin = -Inf, ymax = Inf, fill = ramp_segreg()[5], alpha = 0.12) +
    annotate("rect", xmin = xr[1], xmax = cut_bot, ymin = -Inf, ymax = Inf, fill = race_colors()["Brancos"], alpha = 0.30) +
    band_label((cut_top + xr[2]) / 2, "20 mais segregadas", ramp_segreg()[5]) +
    band_label((xr[1] + cut_bot) / 2, "20 menos segregadas", "#8A6A2E") +
    geom_point(aes(fill = big_metro), shape = 21, size = 3, stroke = 0.45, colour = mds_colors()$outline, alpha = 0.85) +
    geom_text_repel(data = ~ filter(.x, metro_label %in% highlight_metros()),
                    aes(label = metro_label),
                    nudge_y = named_nudge_y, size = 3, family = mds_config()$base_family, colour = mds_colors()$text,
                    box.padding = 0.5, point.padding = 0.3, min.segment.length = 0,
                    segment.colour = mds_colors()$text_muted, segment.size = 0.3, seed = 7, max.overlaps = Inf) +
    scale_fill_manual(values = c(`Até 1 milhão de habitantes` = ramp_segreg()[2],
                                 `Mais que 1 milhão de habitantes` = mds_colors()$green_dark), name = NULL) +
    scale_y_continuous(breaks = seq_along(levels(d$region_lab)), labels = levels(d$region_lab),
                       expand = c(0, 0)) +
    # Limits set in the coordinate system (not the scale) so the band labels above the panel are kept.
    coord_cartesian(ylim = c(0.3, 5.55), clip = "off") +
    scale_x_continuous(labels = lab_num(2), limits = xr, expand = c(0, 0), breaks = seq(0.15, 0.35, 0.05)) +
    labs_mds(title_width = 90, subtitle_width = 130, title = "A segregação brasileira se concentra mais em RMs do Sul e do Sudeste",
             subtitle = "Índice de Dissimilaridade (D) nas 74 regiões metropolitanas, por grande região. Cada ponto é uma RM.",
             x = "Índice de Dissimilaridade (D)", y = NULL) +
    theme_mapa_da_segregacao(grid = "x") +
    theme(legend.position = "bottom", plot.subtitle = element_text(margin = margin(b = 22)), axis.text.y = element_text(face = "bold", size = rel(0.95)),
          panel.border = element_rect(fill = NA, colour = mds_colors()$outline, linewidth = 0.4))
}

#' 08 — Vale do Mamanguape: racial composition of each municipality.
fig_mamanguape <- function(pd) {
  groups <- c("Indígenas", "Negros", "Brancos", "Amarelos")
  d <- pd$munic |>
    filter(name_metro == "RM Vale do Mamanguape") |>
    transmute(name_muni, `Indígenas` = percent_indigena, Negros = percent_preta_ou_parda,
              Brancos = percent_branca, Amarelos = percent_amarela) |>
    mutate(name_muni = fct_reorder(name_muni, `Indígenas`)) |>
    pivot_longer(-name_muni, names_to = "group", values_to = "share") |>
    mutate(group = factor(group, levels = groups),
           label = ifelse(share >= 0.10, pct_br(share), "")) |>
    filter(share >= 0.003)   # drop near-zero slivers (their outline would look like a stray line)
  ggplot(d, aes(x = share, y = name_muni, fill = fct_rev(group))) +
    geom_col(width = 0.7, colour = mds_colors()$outline, linewidth = bar_line()) +
    geom_text(aes(label = label, colour = fct_rev(group)), position = position_stack(vjust = 0.5),
              size = 3.1, fontface = "bold", family = mds_config()$base_family, show.legend = FALSE) +
    scale_fill_manual(values = race_colors(), breaks = groups,
                      labels = c("Indígenas", "Pretos e pardos", "Brancos", "Amarelos"), name = NULL) +
    scale_colour_manual(values = race_text()) +
    scale_x_continuous(labels = lab_pct, expand = c(0, 0)) +
    labs_mds(title = "A RM do Vale do Mamanguape (PB) conta com dois municípios de maioria indígena",
             subtitle = "Composição racial dos municípios da Região Metropolitana do Vale do Mamanguape (PB)",
             x = NULL, y = NULL) +
    legend_top()
}

#' 09 — Decomposition of H for metros with 1 million or more: one 100% bar per metro.
fig_rm_decomposicao_H <- function(pd) {
  parts <- c(share_within_core = "Dentro do núcleo", share_within_others = "Dentro dos demais municípios",
             share_between = "Entre municípios")
  d <- pd$h_decomp |>
    filter(n_total >= mds_config()$min_pop_metro) |>
    mutate(lab = label_place(metro_label, abbrev_state, flag_indig),
           lab = fct_reorder(lab, share_within_core)) |>
    select(lab, share_within_core, share_within_others, share_between) |>
    pivot_longer(starts_with("share"), names_to = "part", values_to = "share") |>
    mutate(part = factor(parts[part], levels = parts),
           txt_col = ifelse(part == "Dentro do núcleo", "white", mds_colors()$green_dark),
           label = ifelse(share >= 0.07, pct_br(share), ""))
  ggplot(d, aes(x = share, y = lab, fill = fct_rev(part))) +
    geom_col(width = 0.72, colour = mds_colors()$outline, linewidth = bar_line()) +
    geom_text(aes(label = label, colour = txt_col), position = position_stack(vjust = 0.5),
              size = 2.9, fontface = "bold", family = mds_config()$base_family) +
    scale_fill_manual(values = setNames(c(ramp_segreg()[6], ramp_segreg()[4], ramp_segreg()[2]), parts),
                      breaks = parts, name = NULL) +
    scale_colour_identity() +
    scale_x_continuous(labels = lab_pct, expand = c(0, 0)) +
    labs_mds(title_width = 100, subtitle_width = 140,
             title = "Em geral, a segregação das metrópoles está concentrada nos núcleos metropolitanos",
             subtitle = "Parte do índice de Theil (H) de cada região metropolitana com 1 milhão de habitantes ou mais que vem de cada componente",
             caption = paste(source_text(), "Núcleo = município mais populoso da RM (na Grande Vitória, Serra). A decomposição depende dos limites municipais. ‡ RMs com ao menos um município com 10% ou mais de indígenas."),
             x = NULL, y = NULL) +
    theme_mapa_da_segregacao(grid = "none") +
    legend_top()
}

#' 10 — V ranking for metros with 1 million or more, bars filled by % negros (Salvador in bold).
fig_rm_ranking_V <- function(pd) {
  d <- pd$metro |>
    filter(n_total >= mds_config()$min_pop_metro) |>
    mutate(lab = paste0(metro_label, " (", abbrev_state, ")"),
           lab = fct_reorder(lab, V),
           highlight = metro_label == "Salvador",
           lab_md = ifelse(highlight, paste0("**", lab, "**"), as.character(lab)))
  plot_ranking_by_negros(d, V, num_br(V, 3), legend_name = "% de pessoas\nnegras na RM", nudge_x = 0.002) +
    scale_x_continuous(labels = lab_num(2), limits = c(0, 0.16), expand = c(0, 0)) +
    labs_mds(title = "Salvador, a metrópole mais negra, é onde as vizinhanças de brancos e negros mais se diferenciam",
             subtitle = "Razão de Variância (V) nas regiões metropolitanas com 1 milhão de habitantes ou mais. V = 0,14 equivale a “brancos e negros têm 14% menos vizinhos do outro grupo do que teriam sem segregação”.",
             x = "Razão de Variância (V)", y = NULL) +
    theme_mapa_da_segregacao(grid = "x") +
    theme(axis.text.y = element_markdown()) +
    legend_inside_bottom_right()
}

#' 11 — Stacked bars: V of Brazil and of the top metros split by scale.
fig_v_escalas <- function(pd) {
  v_scales <- pd$v_scales
  part_fill <- setNames(c(ramp_segreg()[5], ramp_segreg()[3], ramp_segreg()[1]), levels(v_scales$part))
  part_txt  <- setNames(c("white", mds_colors()$green_dark, mds_colors()$green_dark), levels(v_scales$part))
  tot <- v_scales |> group_by(place) |> summarise(V = sum(value), .groups = "drop")
  ggplot(v_scales, aes(x = value, y = place, fill = part)) +
    geom_col(width = 0.66, colour = mds_colors()$outline, linewidth = bar_line(),
             position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(value >= 0.03, num_br(value, 3), ""), colour = part),
              position = position_stack(vjust = 0.5, reverse = TRUE), size = 3.2, family = mds_config()$base_family) +
    geom_text(data = tot, aes(x = V + 0.004, y = place, label = paste0("V = ", num_br(V, 3))), inherit.aes = FALSE,
              hjust = 0, size = 3.3, fontface = "bold", family = mds_config()$base_family, colour = mds_colors()$text) +
    scale_fill_manual(values = part_fill, name = NULL) +
    scale_colour_manual(values = part_txt, guide = "none") +
    scale_x_continuous(labels = lab_num(2), limits = c(0, 0.26), expand = c(0, 0)) +
    labs_mds(title = "No país, a maior parte da separação vem da distância entre regiões; nas metrópoles, vem de dentro das cidades",
             subtitle = paste0("Diferença entre as vizinhanças de brancos e negros (Razão de Variância, V) por escala geográfica, no Brasil e nas seis RMs com maior V. ",
                               "Dentro dos municípios, a média brasileira é ", num_br(pd$national$V - pd$v_muni, 2),
                               "; nas RMs mais segregadas, fica entre 0,10 e 0,14."),
             x = "Razão de Variância (V)", y = NULL) +
    theme_mapa_da_segregacao(grid = "x") +
    legend_top()
}

#' 12 — Typical neighbourhood in the Salvador metro.
fig_salvador_vizinhanca <- function(pd) {
  r <- pd$metro |> filter(metro_label == "Salvador")
  long <- r |> mutate(place = "RM de Salvador") |> neighbourhood_from_row(place) |> neighbourhood_long()
  plot_neighbourhood(long, ncol = 1, composition_label = "Composição da RM") +
    labs_mds(title = "Na RM de Salvador, a pessoa branca tem quase o dobro de vizinhos brancos do que era esperado",
             subtitle = paste0("Brancos são ", pct_br(r$percent_branca), " da RM, mas ", pct_br(r$iso_branca_branca),
                               " dos vizinhos da pessoa branca típica. Razão de Variância (V) = ", num_br(r$V, 3), ", a maior entre as 74 RMs.")) +
    theme(strip.text = element_blank())
}


## 6.3 Cities ------------------------------------------------------------------

# IBGE codes of the 26 state capitals and Brasília.
capital_codes <- function() c("1100205", "1200401", "1302603", "1400100", "1501402", "1600303", "1721000", "2111300",
                              "2211001", "2304400", "2408102", "2507507", "2611606", "2704302", "2800308", "2927408",
                              "3106200", "3205309", "3304557", "3550308", "4106902", "4205407", "4314902", "5002704",
                              "5103403", "5208707", "5300108")

# Dormitory towns of the Belo Horizonte metro highlighted in figure 18.
dormitory_rmbh <- function() c("Ribeirão das Neves", "Ibirité", "Santa Luzia", "Vespasiano", "Esmeraldas", "Sabará")

#' 13 — Distribution of D in the 319 municipalities with 100k+, with a few cities marked.
fig_mun_hist_D <- function(pd) {
  cities <- pd$cities
  med <- median(cities$dissimilarity)
  # Height (number of municipalities) of each city's label.
  label_y <- c(`Águas Lindas de Goiás (GO)` = 36, `Salvador (BA)` = 52, `São Paulo (SP)` = 30, `Nova Lima (MG)` = 22)
  marks <- cities |>
    filter(city_label %in% names(label_y)) |>
    mutate(y = label_y[city_label],
           name_muni = ifelse(name_muni == "Águas Lindas de Goiás", "Águas Lindas\nde Goiás", name_muni))
  ggplot(cities, aes(x = dissimilarity)) +
    geom_histogram(binwidth = 0.02, boundary = 0, fill = ramp_segreg()[5], colour = mds_colors()$outline, linewidth = bar_line()) +
    geom_vline(xintercept = med, linetype = "22", colour = mds_colors()$green_dark) +
    annotate("text", x = med - 0.004, y = 55, label = paste0("mediana ", num_br(med, 2)), hjust = 1, size = 3.2,
             family = mds_config()$base_family, colour = mds_colors()$green_dark) +
    geom_segment(data = marks, aes(x = dissimilarity, xend = dissimilarity, y = 0, yend = y - 1.5),
                 colour = mds_colors()$text_muted, linewidth = 0.35) +
    # Labels near the edges are left/right aligned so they stay inside the panel.
    geom_text(data = marks, aes(x = dissimilarity, y = y, label = paste0(name_muni, " ", num_br(dissimilarity, 2)),
                                hjust = ifelse(dissimilarity < 0.12, 0, ifelse(dissimilarity > 0.36, 1, 0.5))),
              vjust = 0, size = 3, family = mds_config()$base_family, colour = mds_colors()$text_muted) +
    scale_x_continuous(labels = lab_num(2), breaks = seq(0.1, 0.4, 0.05), limits = c(0.06, 0.42), expand = c(0, 0)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs_mds(title = "No conjunto das cidades brasileiras, a segregação varia bastante, com alguns casos extremos",
             subtitle = "Distribuição do Índice de Dissimilaridade (D) nos 319 municípios com 100 mil habitantes ou mais",
             x = "Índice de Dissimilaridade (D)", y = "Nº de municípios") +
    theme_mapa_da_segregacao(grid = "y")
}

#' 14 — D ranking for the 27 capitals; in parentheses, the position among the cities
#' with 100,000 inhabitants or more (same style as the metro ranking).
fig_cap_ranking_D <- function(pd) {
  d <- pd$munic |>
    filter(n_total >= mds_config()$min_pop_city) |>
    mutate(rank_D_city = rank(-dissimilarity, ties.method = "min"), n_city = n()) |>
    filter(code_muni %in% capital_codes()) |>
    mutate(lab = fct_reorder(label_place(name_muni, abbrev_state), dissimilarity),
           value_lab = paste0(num_br(dissimilarity, 3), "  (", rank_D_city, "ª de ", n_city, ")"))
  stopifnot(nrow(d) == 27)
  plot_ranking_D(d, fill = ramp_segreg()[5], x_max = 0.43) +
    labs_mds(title = "As sete capitais mais segregadas estão no Sul e no Sudeste",
             subtitle = paste0("Índice de Dissimilaridade (D) nas 27 capitais. Entre parênteses, a posição entre os ",
                               unique(d$n_city), " municípios com 100 mil habitantes ou mais."),
             x = "Índice de Dissimilaridade (D)", y = NULL) +
    theme_mapa_da_segregacao(grid = "x")
}

#' 15 — Top 10 and bottom 10 municipalities by D (two aligned panels, common scale).
fig_mun_ranking_D <- function(pd) {
  cities <- pd$cities
  d <- bind_rows(
    cities |> slice_max(dissimilarity, n = 10) |> mutate(panel = "10 mais segregados"),
    cities |> slice_min(dissimilarity, n = 10) |> mutate(panel = "10 menos segregados")
  ) |>
    mutate(panel = fct_inorder(panel),
           lab = tidytext_reorder(city_label, dissimilarity, panel))
  ggplot(d, aes(x = dissimilarity, y = lab)) +
    geom_col(aes(fill = panel), width = 0.7, colour = mds_colors()$outline, linewidth = bar_line()) +
    geom_bar_value(aes(label = num_br(dissimilarity, 2)), nudge_x = 0.006) +
    facet_wrap(~ panel, scales = "free_y") +
    scale_y_discrete(labels = function(x) sub("___.*$", "", x)) +
    scale_fill_manual(values = c(ramp_segreg()[6], ramp_segreg()[3]), guide = "none") +
    scale_x_continuous(labels = lab_num(1), limits = c(0, 0.43), breaks = c(0, 0.1, 0.2, 0.3, 0.4), expand = c(0, 0)) +
    labs_mds(title_width = 100, subtitle_width = 140, title = "Cidades com enclaves de alta renda são as mais segregadas; periferias metropolitanas aparecem como menos segregadas (mas não exatamente integradas)",
             subtitle = "Índice de Dissimilaridade (D) nos municípios com 100 mil habitantes ou mais",
             x = "Índice de Dissimilaridade (D)", y = NULL) +
    theme_mapa_da_segregacao(grid = "x") +
    theme(panel.spacing.x = unit(2, "lines"))
}

#' City cases: typical neighbourhood in two cities side by side, with D and rank in
#' the panel title, and a dashed line at the city's share of negros.
fig_caso <- function(pd, city_labels, title, subtitle) {
  d <- pd$cities |>
    filter(city_label %in% city_labels) |>
    mutate(city_label = factor(city_label, levels = city_labels),
           place = paste0("**", city_label, "**  <span style='color:", mds_colors()$text_muted, "'>D = ",
                          num_br(dissimilarity, 2), " · ", rank_D, "º de 319</span>")) |>
    arrange(city_label) |>
    mutate(place = fct_inorder(place))
  rows <- neighbourhood_from_row(d, place)
  long <- neighbourhood_long(rows)
  plot_neighbourhood(long, ncol = 2, composition_label = "Composição\nda cidade") +
    # Dashed line: share of negros in the whole city (what every neighbourhood would have without segregation).
    geom_vline(data = rows, aes(xintercept = pct_negros), linetype = "22", colour = mds_colors()$green_dark, linewidth = 0.45) +
    labs_mds(title = title, subtitle = paste(subtitle, "A linha tracejada marca a proporção de negros na cidade."),
             title_width = 100, subtitle_width = 140) +
    theme(strip.text = element_markdown(hjust = 0, size = rel(0.95)))
}

#' 16 — Gated communities: Nova Lima and Santana de Parnaíba.
fig_caso_condominios <- function(pd) {
  fig_caso(pd, c("Nova Lima (MG)", "Santana de Parnaíba (SP)"),
           title = "Condomínios fechados: padrão que coloca pessoas brancas com mais vizinhos brancos",
           subtitle = "Composição da cidade e vizinhança típica de negros e brancos em Nova Lima e Santana de Parnaíba.")
}

#' 17 — "Morro e asfalto": Niterói and Vitória.
fig_caso_morro_asfalto <- function(pd) {
  fig_caso(pd, c("Niterói (RJ)", "Vitória (ES)"),
           title = "Morro e asfalto: proximidade física, distância social",
           subtitle = "Composição da cidade e vizinhança típica de negros e brancos em Niterói e Vitória.")
}

#' 18 — Belo Horizonte metro: municipalities with 50k+ ranked by D, bars filled by
#' the share of negros, dormitory towns highlighted.
fig_rmbh_entorno <- function(pd) {
  rm <- pd$munic |> filter(name_metro == "RM Belo Horizonte")
  entorno <- rm |> filter(name_muni != "Belo Horizonte") |>
    summarise(n = n(), pop = sum(n_total), pct = sum(n_preta_ou_parda) / sum(n_total))
  pct_bh <- rm$percent_preta_ou_parda[rm$name_muni == "Belo Horizonte"]
  d <- rm |>
    filter(n_total >= 5e4) |>
    mutate(highlight = name_muni %in% dormitory_rmbh(),
           lab = ifelse(name_muni == "Belo Horizonte", "Belo Horizonte (núcleo)", name_muni),
           lab_md = ifelse(highlight, paste0("**", lab, "**"), lab),
           lab = fct_reorder(lab, dissimilarity))
  plot_ranking_by_negros(d, dissimilarity,
                         paste0("D = ", num_br(dissimilarity, 2), "  ·  ", pct_br(percent_preta_ou_parda), " negros"),
                         legend_name = "% de pessoas\nnegras no município", nudge_x = 0.004) +
    scale_x_continuous(labels = lab_num(2), limits = c(0, 0.52), breaks = seq(0, 0.4, 0.1), expand = c(0, 0)) +
    labs_mds(title = "Cidades-dormitório: na RM de Belo Horizonte, as periferias são mais negras e mais homogêneas por dentro",
             subtitle = paste0("Índice de Dissimilaridade (D) em Belo Horizonte e nos municípios da RM com 50 mil habitantes ou mais. Os ",
                               entorno$n, " demais municípios da RM somam ", num_br(entorno$pop / 1e6, 1), " milhões de habitantes, ",
                               pct_br(entorno$pct), " deles negros, contra ",
                               pct_br(pct_bh), " na capital. Em destaque, cidades-dormitório."),
             caption = paste(source_text(), "RM de Belo Horizonte com o colar metropolitano (50 municípios)."),
             x = "Índice de Dissimilaridade (D)", y = NULL) +
    theme_mapa_da_segregacao(grid = "x") +
    theme(axis.text.y = element_markdown()) +
    legend_inside_bottom_right()
}


# 7. Tables from municipal and metro indicators --------------------------------

## 7.0 Appendix tables of the Panorama -----------------------------------------

#' All 74 metros, ordered by D, with ranks D / H / V and the ‡ / † marks.
table_74_rms <- function(pd) {
  pd$metro |>
    left_join(pd$h_decomp |> select(name_metro, share_between), by = "name_metro") |>
    arrange(rank_D) |>
    transmute(
      posicao_D = rank_D,
      regiao_metropolitana = paste0(metro_label, ifelse(flag_small, " †", ""), ifelse(flag_indig, " ‡", "")),
      uf = abbrev_state, regiao = name_region,
      pop_mil = round(n_total / 1000), n_municipios = n_munis,
      pct_pretos_pardos = round(100 * percent_preta_ou_parda, 1),
      D = round(dissimilarity, 3), H = round(index_h, 3),
      negro_tipico_pct_viz_negros = round(100 * iso_pp_pp, 1),
      branco_tipico_pct_viz_negros = round(100 * exp_branca_pp, 1),
      V = round(V, 3),
      pct_H_entre_municipios = round(100 * share_between, 1),
      posicao_D_H_V = paste(rank_D, rank_H, rank_V, sep = " / ")
    )
}

#' H decomposition of the São Paulo metro (table in the text).
table_decomposicao_H_RMSP <- function(pd) {
  pd$h_decomp |>
    filter(name_metro == "RM São Paulo") |>
    transmute(H_RM = index_h, peso_capital = core_w, H_capital = core_H, contrib_capital = within_core,
              peso_demais = others_w, H_medio_demais = others_H, contrib_demais = within_others,
              contrib_entre = between,
              pct_capital = within_core / H_rebuilt, pct_demais = within_others / H_rebuilt, pct_entre = between / H_rebuilt) |>
    mutate(across(everything(), ~ round(.x, 4)))
}


## 7.1 Formatting helpers ------------------------------------------------------

#' Population in thousands with a thousands dot (e.g. 1.234).
fmt_pop_mil <- function(n) num_br(n / 1000, 0)

#' Index with three decimals and a decimal comma (e.g. 0,356).
fmt_index <- function(x) num_br(x, 3)

#' "Per 100" figure with no decimals (e.g. 0.653 -> "65").
fmt_per100 <- function(x) num_br(100 * x, 0)

#' Add ranks of D, H and V (1 = most segregated) within the rows of `df`.
#' Ties get the lowest rank, as in every table of the Panorama.
add_ranks <- function(df) {
  df |>
    mutate(rank_D = min_rank(desc(dissimilarity)),
           rank_H = min_rank(desc(index_h)),
           rank_V = min_rank(desc(V)))
}

#' Indicator table in the layout used in the Panorama (capitals, top/bottom 10
#' cities): one row per place, values formatted in Portuguese.
#' @param df Rows of the municipal table, already ordered and with rank_* columns.
#' @param place_label Header of the place column ("Capital", "Município"...).
#' @param n_ref Number of places the ranks refer to (shown in the header).
format_indicator_table <- function(df, place_label, n_ref) {
  df |>
    transmute(
      `#` = row_number(),
      !!place_label := name_muni,
      UF = abbrev_state,
      `Pop. (mil)` = fmt_pop_mil(n_total),
      `% pretos e pardos` = pct_br(percent_preta_ou_parda, 1),
      D = fmt_index(dissimilarity),
      H = fmt_index(index_h),
      `Negro: % vizinhos negros` = pct_br(iso_pp_pp, 1),
      `Branco: % vizinhos negros` = pct_br(exp_branca_pp, 1),
      V = fmt_index(V),
      !!paste0("Posição D / H / V (de ", n_ref, ")") := paste(rank_D, rank_H, rank_V, sep = " / ")
    )
}


## 7.2 Capitals ----------------------------------------------------------------

#' The 27 capitals with ranks among the capitals (rank_*) and among the
#' municipalities with 100k+ (rank_*_city). Unformatted, for further use.
capitals_indicators <- function(pd) {
  in_cities <- pd$cities |> select(code_muni, rank_D_city = rank_D, rank_H_city = rank_H, rank_V_city = rank_V)
  out <- pd$munic |>
    filter(code_muni %in% capital_codes()) |>
    add_ranks() |>
    left_join(in_cities, by = "code_muni")
  stopifnot(nrow(out) == 27)
  out
}

#' Table: the 27 capitals ordered by D or by V (tables added to the Panorama).
#' Ranks are among the 27 capitals.
table_capitals <- function(pd, order_by = c("D", "V")) {
  order_by <- match.arg(order_by)
  d <- capitals_indicators(pd)
  d <- if (order_by == "D") arrange(d, desc(dissimilarity)) else arrange(d, desc(V))
  format_indicator_table(d, "Capital", 27)
}

#' Table for the press (G1 / Agnes): one simple table, ordered by D, that says
#' how many black neighbours, out of 100, the typical black and the typical
#' white person have. The difference between the two is V in points.
table_capitals_neighbours <- function(pd) {
  capitals_indicators(pd) |>
    arrange(rank_D) |>
    transmute(
      `#` = rank_D,
      Capital = name_muni,
      UF = abbrev_state,
      `% negros na cidade` = pct_br(percent_preta_ou_parda),
      `% brancos na cidade` = pct_br(percent_branca),
      `Índice de Dissimilaridade (D)` = fmt_index(dissimilarity),
      `Posição entre as cidades com 100 mil hab. ou mais` = paste0(rank_D_city, "ª de ", nrow(pd$cities)),
      `Pessoa negra: vizinhos negros a cada 100` = fmt_per100(iso_pp_pp),
      `Pessoa branca: vizinhos negros a cada 100` = fmt_per100(exp_branca_pp),
      `Diferença (pontos)` = fmt_per100(V)
    )
}


## 7.3 Municipalities with 100k+ -----------------------------------------------

#' Table: top or bottom `n` municipalities (100k+) by D, ranks among the 319.
table_cities_extremes <- function(pd, n = 10, side = c("top", "bottom")) {
  side <- match.arg(side)
  d <- if (side == "top") slice_max(pd$cities, dissimilarity, n = n) else slice_min(pd$cities, dissimilarity, n = n)
  format_indicator_table(d, "Município", nrow(pd$cities))
}

#' Quick facts about one municipality: composition, D, V, typical neighbourhoods
#' (per 100) and ranks among the 100k+ municipalities and within its metro.
#' Used to answer press questions about a specific city.
place_profile <- function(pd, name, uf) {
  m <- pd$munic |> filter(name_muni == name, abbrev_state == uf)
  stopifnot(nrow(m) == 1)
  in_metro <- if (!is.na(m$name_metro)) {
    pd$munic |> filter(name_metro == m$name_metro) |> add_ranks() |> filter(code_muni == m$code_muni)
  } else NULL
  in_cities <- pd$cities |> filter(code_muni == m$code_muni)
  tibble(
    municipio = name, uf = uf, rm = m$name_metro,
    pop = m$n_total,
    pct_negros = m$percent_preta_ou_parda, pct_brancos = m$percent_branca,
    D = m$dissimilarity, V = m$V,
    negro_viz_negros_100  = 100 * m$iso_pp_pp,
    branco_viz_negros_100 = 100 * m$exp_branca_pp,
    branco_viz_brancos_100 = 100 * m$iso_branca_branca,
    rank_D_cities = if (nrow(in_cities)) in_cities$rank_D else NA_integer_,
    n_cities = nrow(pd$cities),
    rank_D_metro = if (!is.null(in_metro)) in_metro$rank_D else NA_integer_,
    n_metro = if (!is.null(in_metro)) sum(pd$munic$name_metro == m$name_metro, na.rm = TRUE) else NA_integer_,
    median_D_cities = median(pd$cities$dissimilarity)
  )
}

#' Ranking of D within an arbitrary set of municipalities (e.g. a metro, or the
#' "região de Americana"). `codes` are IBGE codes; if NULL, `metro` is used.
table_local_ranking <- function(pd, codes = NULL, metro = NULL) {
  d <- if (!is.null(codes)) filter(pd$munic, code_muni %in% codes) else filter(pd$munic, name_metro == metro)
  ranks_319 <- pd$cities |> select(code_muni, rank_D_city = rank_D)
  d |>
    add_ranks() |>
    left_join(ranks_319, by = "code_muni") |>
    arrange(rank_D) |>
    transmute(
      `#` = rank_D, Município = name_muni, UF = abbrev_state,
      `Pop. (mil)` = fmt_pop_mil(n_total),
      `% negros` = pct_br(percent_preta_ou_parda), `% brancos` = pct_br(percent_branca),
      D = fmt_index(dissimilarity), V = fmt_index(V),
      `Posição D entre as cidades com 100 mil hab. ou mais` =
        ifelse(is.na(rank_D_city), "—", paste0(rank_D_city, "ª de ", nrow(pd$cities)))
    )
}


## 7.4 States ------------------------------------------------------------------

#' State indicators aggregated exactly from the municipal indices: V (isolation
#' and exposure weighted by group size) and the part of V that comes from
#' differences between municipalities of the state. State D cannot be rebuilt
#' from municipal values (it needs the tracts), so it is not reported.
states_indicators <- function(pd) {
  pd$munic |>
    group_by(abbrev_state, name_state, name_region) |>
    group_modify(\(d, key) tibble(
      n_total = sum(d$n_total),
      percent_preta_ou_parda = sum(d$n_preta_ou_parda) / sum(d$n_total),
      iso_pp_pp     = sum(d$n_preta_ou_parda * d$iso_pp_pp) / sum(d$n_preta_ou_parda),
      exp_branca_pp = sum(d$n_branca * d$exp_branca_pp) / sum(d$n_branca),
      V_between_munis = v_between(d, code_muni)
    )) |>
    ungroup() |>
    mutate(V = iso_pp_pp - exp_branca_pp,
           V_within_munis = V - V_between_munis,
           rank_V = min_rank(desc(V)))
}

#' Table: the 26 states and the Distrito Federal ordered by V (Panorama table),
#' with the split between and within municipalities.
table_states_V <- function(pd) {
  states_indicators(pd) |>
    arrange(rank_V) |>
    transmute(
      `#` = rank_V, Estado = name_state, UF = abbrev_state,
      `Pop. (mil)` = fmt_pop_mil(n_total),
      `% pretos e pardos` = pct_br(percent_preta_ou_parda, 1),
      `Negro: % vizinhos negros` = pct_br(iso_pp_pp, 1),
      `Branco: % vizinhos negros` = pct_br(exp_branca_pp, 1),
      V = fmt_index(V),
      `V entre municípios` = fmt_index(V_between_munis),
      `V dentro dos municípios` = fmt_index(V_within_munis)
    )
}


## 7.5 National V and its decomposition ----------------------------------------

#' Table: national V split by nested geographic level (figure 03 in numbers).
table_v_decomposition <- function(pd) {
  pd$v_decomp |>
    transmute(Escala = str_replace_all(as.character(level), "\n", " "),
              `Parte do V` = fmt_index(value),
              `% do V` = pct_br(share)) |>
    bind_rows(tibble(Escala = "Total (Brasil)", `Parte do V` = fmt_index(pd$national$V), `% do V` = "100%"))
}

#' "Shuffling" thought experiment for the national V: what would be left if
#' people were shuffled at random inside each municipality, each state or each
#' region (the remaining V is the part between those units). Also splits the
#' within-municipality part into the black excess and the white deficit, i.e.
#' how much more black neighbours the typical black person has, and how much
#' fewer the typical white person has, than the share of negros in their own
#' municipality.
v_counterfactuals <- function(pd) {
  munic <- pd$munic
  nat <- pd$national
  # Share of negros of the municipality, weighted by each group.
  own_muni_negro  <- sum(munic$n_preta_ou_parda * munic$percent_preta_ou_parda) / sum(munic$n_preta_ou_parda)
  own_muni_branco <- sum(munic$n_branca * munic$percent_preta_ou_parda) / sum(munic$n_branca)
  tibble(
    cenario = c("Observado (Brasil)",
                "Embaralhando as pessoas dentro de cada município",
                "Embaralhando dentro de cada estado",
                "Embaralhando dentro de cada grande região"),
    V = c(nat$V, pd$v_muni, v_between(munic, abbrev_state), v_between(munic, name_region))
  ) |>
    mutate(pontos = 100 * V) |>
    bind_rows(tibble(
      cenario = c("Dentro dos municípios: excesso de vizinhos negros da pessoa negra",
                  "Dentro dos municípios: falta de vizinhos negros da pessoa branca"),
      V = c(nat$iso_pp - own_muni_negro, own_muni_branco - nat$exp_br_pp),
      pontos = 100 * V))
}

#' Table: municipalities and population by V class ("duas camadas", figure 05).
table_v_classes <- function(pd) {
  pd$v_classes |>
    transmute(`Faixa de V` = as.character(cls), `Nº de municípios` = n,
              `% dos municípios` = pct_br(Municípios, 1), `% da população` = pct_br(População, 1))
}

#' Table: population-weighted V by municipal size (figure 05, panel B), plus the
#' overall population-weighted municipal V (0,067 in the Panorama).
table_v_by_size <- function(pd) {
  pd$v_by_size |>
    transmute(Porte = as.character(size), `Nº de municípios` = n, `V médio` = fmt_index(V)) |>
    bind_rows(tibble(Porte = "Todos os municípios", `Nº de municípios` = nrow(pd$munic),
                     `V médio` = fmt_index(weighted.mean(pd$munic$V, pd$munic$n_total))))
}


## 7.6 Metropolitan regions ----------------------------------------------------

#' Profile of one metro: D, H, V with ranks among the 74, the exact H
#' decomposition (core / other municipalities / between) and the V split
#' between and within municipalities.
metro_profile <- function(pd, metro) {
  m <- pd$metro |> filter(name_metro == metro)
  h <- pd$h_decomp |> filter(name_metro == metro)
  stopifnot(nrow(m) == 1)
  v_bt <- v_between(filter(pd$munic, name_metro == metro), code_muni)
  tibble(
    rm = metro, nucleo = h$core_name, n_municipios = h$n_munis, pop = m$n_total,
    pct_negros = m$percent_preta_ou_parda, pct_brancos = m$percent_branca,
    D = m$dissimilarity, rank_D = m$rank_D,
    H = m$index_h, rank_H = m$rank_H,
    V = m$V, rank_V = m$rank_V, n_rms = nrow(pd$metro),
    pct_H_nucleo = h$share_within_core, pct_H_demais = h$share_within_others, pct_H_entre = h$share_between,
    V_entre_municipios = v_bt, V_dentro_municipios = m$V - v_bt, pct_V_entre = v_bt / m$V
  )
}

#' Table: municipalities of one metro ordered by D, with V (e.g. Grande Rio).
table_metro_members <- function(pd, metro, min_pop = 0) {
  table_local_ranking(pd, codes = pd$munic |> filter(name_metro == metro, n_total >= min_pop) |> pull(code_muni))
}


# 8. Tracts and neighbourhoods -------------------------------------------------

# The segregbr gold table has one row per tract and unit (unit_type "muni" or
# "metro"), plus "Total" rows. On tract rows, dissimilarity, index_h, exp_* and
# iso_* are CONTRIBUTIONS to the index of the unit, so they can be summed over
# any set of tracts (e.g. a bairro). For the press, bairros are compared with
# their city by composition (difference in points of % brancos or % negros), not
# by their contribution to D or V, which is driven by the size of the bairro.

## 8.1 Reading and preparing tracts --------------------------------------------

#' Read the tract rows (municipal unit, mds_config()$year) without geometry.
#' By default from the yearly gold file, sf_segregation_indices_<year>.parquet
#' (it keeps the bairro, district and subdistrict columns); `file` can also be a CSV export with the
#' same columns. Stops early if the bairro / district / subdistrict columns are
#' missing (main.R used to drop them from the all-years file): in that case
#' use the yearly file, sf_segregation_indices_<year>.parquet.
read_tracts <- function(file = file.path(mds_config()$data_dir,
                                         paste0("sf_segregation_indices_", mds_config()$year, ".parquet"))) {
  code_cols <- c("code_tract", "code_muni", "code_neighborhood", "code_district",
                 "code_subdistrict", "code_state", "code_region")
  if (grepl("\\.parquet$", file)) {
    out <- read_gold("muni", totals = FALSE, with_geometry = FALSE, file = file)
  } else {
    out <- read_csv(file, show_col_types = FALSE, guess_max = 1e5,
                    col_types = cols(.default = col_guess(), !!!setNames(rep(list(col_character()), length(code_cols)), code_cols)))
  }
  needed <- c("name_neighborhood", "name_district", "name_subdistrict")
  missing <- setdiff(needed, names(out))
  # The all-years file may lack the bairro columns (main.R dropped them): fall
  # back to the yearly gold file, which keeps them, when it exists.
  yearly <- file.path(mds_config()$data_dir, paste0("sf_segregation_indices_", mds_config()$year, ".parquet"))
  if (length(missing) > 0 && grepl("\\.parquet$", file) && normalizePath(file, mustWork = FALSE) != normalizePath(yearly, mustWork = FALSE) &&
      file.exists(yearly)) {
    message(basename(file), " has no ", paste(missing, collapse = ", "), "; reading tracts from ", yearly)
    return(read_tracts(yearly))
  }
  if (length(missing) > 0) {
    stop(file, " has no ", paste(missing, collapse = ", "), ", needed for the bairro tables. ",
         "Use the yearly gold file (sf_segregation_indices_", mds_config()$year, ".parquet) or keep ",
         "these columns in main.R.", call. = FALSE)
  }
  mutate(out, across(any_of(code_cols), as.character))
}

#' Intra-urban division used for each capital. IBGE bairros by default; São
#' Paulo has no bairros in the Census and uses its 96 districts; Brasília uses
#' its 33 Regiões Administrativas and Goiânia its 63 UTPs (both stored as
#' subdistricts). Rio Branco, Palmas and São Luís have no intra-urban division.
capital_area_levels <- function() {
  tibble::tribble(
    ~code_muni, ~level,         ~area_label,
    "3550308",  "district",     "distrito",                  # São Paulo
    "5300108",  "subdistrict",  "região administrativa",     # Brasília
    "5208707",  "subdistrict",  "unidade territorial"        # Goiânia
  )
}

#' Tract rows of a set of municipalities, ready for aggregation:
#'   - keeps 2022, the municipal unit (unit_type "muni"), inhabited tracts, and
#'     drops the "Total" rows (one stray "Total" row in Porto Velho doubled its D);
#'   - adds `area` (bairro, district or subdistrict, per `area_levels`);
#'   - adds city references computed on ALL tracts of the city, before any
#'     tract without area is dropped: D_city, N_br_city, N_pp_city, N_city,
#'     B_city (% brancos), P_city (% negros);
#'   - adds the centred V contribution of each tract,
#'     v_contrib = (pp_i/N_pp - br_i/N_br) * (p_i - P_city), which sums to the city V;
#'   - with `metro_ref = TRUE`, adds the metro composition B_rm and P_rm.
prepare_tracts <- function(tracts, codes = NULL, metro = NULL, area_levels = capital_area_levels(),
                           metro_ref = FALSE) {
  tr <- tracts
  if ("year" %in% names(tr)) tr <- filter(tr, year == 2022)
  if ("unit_type" %in% names(tr)) tr <- filter(tr, unit_type == "muni")
  if (!is.null(codes)) tr <- filter(tr, code_muni %in% codes)
  if (!is.null(metro)) tr <- filter(tr, name_metro == metro)
  tr <- tr |>
    filter(code_tract != "Total", !is.na(n_total), n_total > 0) |>
    distinct(code_tract, .keep_all = TRUE) |>
    left_join(area_levels, by = "code_muni") |>
    mutate(level = coalesce(level, "neighborhood"),
           area_label = coalesce(area_label, "bairro"),
           area = case_when(level == "district" ~ name_district,
                            level == "subdistrict" ~ name_subdistrict,
                            TRUE ~ name_neighborhood),
           area = na_if(as.character(area), "NA")) |>
    group_by(code_muni) |>
    mutate(D_city = sum(dissimilarity),
           N_br_city = sum(n_branca), N_pp_city = sum(n_preta_ou_parda), N_city = sum(n_total),
           B_city = N_br_city / N_city, P_city = N_pp_city / N_city,
           v_contrib = (n_preta_ou_parda / N_pp_city - n_branca / N_br_city) * (percent_preta_ou_parda - P_city)) |>
    ungroup()
  if (metro_ref) {
    tr <- tr |>
      group_by(name_metro) |>
      mutate(B_rm = sum(n_branca) / sum(n_total), P_rm = sum(n_preta_ou_parda) / sum(n_total)) |>
      ungroup()
  }
  tr
}

#' Coverage of the intra-urban division in each city: number of tracts and
#' areas, and the share of the population living in tracts without an area
#' (1 = the city has no division at all). Cities with partial coverage in 2022:
#' Porto Velho (38%), Cuiabá (20%), Teresina (9%), Boa Vista (7%), Macapá (6%),
#' Florianópolis (3%).
area_coverage <- function(tr) {
  tr |>
    group_by(code_muni, name_muni, area_label) |>
    summarise(n_tracts = n(), n_areas = n_distinct(area, na.rm = TRUE),
              pop_without_area = sum(n_total[is.na(area)]) / sum(n_total),
              D_city = first(D_city), .groups = "drop") |>
    arrange(desc(pop_without_area))
}


## 8.2 Aggregating tracts into areas -------------------------------------------

#' One row per area (bairro, district, RA): population, composition, difference
#' to the city (and to the metro, if B_rm is present), the "vezes" ratio and the
#' area's contribution to the city D and V (kept for reference only).
#' viz_br_br / viz_pp_pp: share of white (black) neighbours of the typical white
#' (black) resident of the area.
aggregate_areas <- function(tr) {
  has_rm <- "B_rm" %in% names(tr)
  tr |>
    filter(!is.na(area)) |>
    group_by(code_muni, name_muni, abbrev_state, name_metro, area_label, area) |>
    summarise(n_total = sum(n_total), n_branca = sum(n_branca), n_negra = sum(n_preta_ou_parda),
              D_contrib = sum(dissimilarity), V_contrib = sum(v_contrib),
              iso_br = sum(iso_branca_branca), iso_pp = sum(iso_pp_pp),
              across(c(D_city, B_city, P_city, N_br_city, N_pp_city, any_of(c("B_rm", "P_rm"))), first),
              .groups = "drop") |>
    mutate(pct_branca = n_branca / n_total, pct_negra = n_negra / n_total,
           dif_branca = pct_branca - B_city, dif_negra = pct_negra - P_city,
           vezes_branca = pct_branca / B_city, vezes_negra = pct_negra / P_city,
           share_D = D_contrib / D_city,
           viz_br_br = iso_br / (n_branca / N_br_city),
           viz_pp_pp = iso_pp / (n_negra / N_pp_city),
           tipo = ifelse(dif_branca > 0, "mais branca que a cidade", "mais negra que a cidade")) |>
    (\(d) if (has_rm) mutate(d, dif_branca_rm = pct_branca - B_rm, dif_negra_rm = pct_negra - P_rm,
                             vezes_branca_rm = pct_branca / B_rm, vezes_negra_rm = pct_negra / P_rm) else d)()
}


## 8.3 Press tables of areas ---------------------------------------------------

#' Areas whose composition is furthest from the reference (the city, or the
#' metro with ref = "metro"), for the whitest (group = "branca") or blackest
#' (group = "negra") areas.
#' @param min_pop Minimum population of the area (5,000 by default; Vitória used 2,000).
#' @param one_per_city TRUE = the most extreme area of each city (one row per city).
area_extremes <- function(areas, group = c("branca", "negra"), ref = c("city", "metro"),
                          n = 10, min_pop = 5000, one_per_city = FALSE) {
  group <- match.arg(group); ref <- match.arg(ref)
  dif_col <- paste0("dif_", group, if (ref == "metro") "_rm" else "")
  d <- areas |>
    filter(n_total >= min_pop) |>
    mutate(.dif = .data[[dif_col]])
  if (one_per_city) d <- d |> group_by(code_muni) |> slice_max(.dif, n = 1, with_ties = FALSE) |> ungroup()
  d |> slice_max(.dif, n = if (one_per_city) Inf else n, with_ties = FALSE) |> select(-.dif)
}

#' Press layout of an area table (the format agreed for G1 and O Globo):
#'   #, Bairro, Capital/Município, % negros (bairro / cidade), % brancos (bairro /
#'   cidade), difference in points of the chosen group and the "vezes" ratio
#'   (two decimals, so that 59% x 1,4 does not look like a rounding error).
#' With ref = "metro", the reference columns are the metro instead of the city.
format_area_table <- function(x, group = c("branca", "negra"), ref = c("city", "metro"),
                              place_label = "Capital") {
  group <- match.arg(group); ref <- match.arg(ref)
  ref_txt <- if (ref == "metro") "na RM" else "na cidade"
  B_ref <- if (ref == "metro") x$B_rm else x$B_city
  P_ref <- if (ref == "metro") x$P_rm else x$P_city
  grp <- if (group == "branca") "brancos" else "negros"
  dif <- if (group == "branca") x$pct_branca - B_ref else x$pct_negra - P_ref
  vez <- if (group == "branca") x$pct_branca / B_ref else x$pct_negra / P_ref
  tibble(
    `#` = seq_len(nrow(x)),
    Bairro = x$area,
    !!place_label := x$name_muni,
    `% negros no bairro` = pct_br(x$pct_negra),
    !!paste("% negros", ref_txt) := pct_br(P_ref),
    `% brancos no bairro` = pct_br(x$pct_branca),
    !!paste("% brancos", ref_txt) := pct_br(B_ref),
    !!paste0("Diferença de ", grp, " (pontos)") := paste0(ifelse(dif >= 0, "+", ""), num_br(100 * dif, 0)),
    !!paste0("Vezes (% de ", grp, " no bairro ÷ ", ref_txt, ")") := num_br(vez, 2),
    `População do bairro` = format(x$n_total, big.mark = ".", decimal.mark = ",")
  )
}

#' Shortcut: press table of the most extreme areas in one step.
table_area_extremes <- function(areas, group = "branca", ref = "city", n = 10, min_pop = 5000,
                                one_per_city = FALSE, place_label = "Capital") {
  area_extremes(areas, group, ref, n, min_pop, one_per_city) |>
    format_area_table(group, ref, place_label)
}


## 8.4 Tract-level views -------------------------------------------------------

#' The `n` tracts with the highest share of a group in one municipality (e.g. the
#' white enclaves of Nova Lima and Vitória). If `tracts_sf` (an sf version of
#' the same tracts) is given, a point inside each tract (lon, lat) is added, to
#' locate the enclave when the city has no bairros (Nova Lima).
top_tracts <- function(tr, code, var = percent_branca, n = 10, min_pop = 100, tracts_sf = NULL) {
  out <- tr |>
    filter(code_muni == code, n_total >= min_pop) |>
    slice_max({{ var }}, n = n, with_ties = FALSE) |>
    select(code_tract, name_muni, any_of("area"), n_total, percent_branca, percent_preta_ou_parda)
  if (nrow(out) == 0) warning("No tracts found for municipality ", code)
  if (!is.null(tracts_sf) && nrow(out) > 0) {
    pts <- tracts_sf |>
      filter(code_tract %in% out$code_tract) |>
      distinct(code_tract, .keep_all = TRUE) |>
      st_make_valid() |> st_point_on_surface() |> st_transform(4326)
    xy <- st_coordinates(pts)
    out <- out |> left_join(tibble(code_tract = pts$code_tract, lon = xy[, 1], lat = xy[, 2]), by = "code_tract")
  }
  out
}

#' Contrast inside one area (e.g. Vila Isabel, a 60% white bairro): tracts where
#' negros are `threshold` or more of the residents versus the rest of the area.
#' Tracts with fewer than `min_tract_pop` residents are ignored in the first
#' group, so that tiny tracts do not drive the count.
area_internal_contrast <- function(tr, code, area_name, threshold = 0.6, min_tract_pop = 100) {
  tr |>
    filter(code_muni == code, area == area_name) |>
    mutate(grupo = ifelse(percent_preta_ou_parda >= threshold & n_total >= min_tract_pop,
                          paste0("Setores com ", pct_br(threshold), " ou mais de negros"),
                          "Demais setores do bairro")) |>
    group_by(grupo) |>
    summarise(n_setores = n(), pop = sum(n_total),
              pct_negros = sum(n_preta_ou_parda) / sum(n_total),
              pct_brancos = sum(n_branca) / sum(n_total), .groups = "drop") |>
    bind_rows(tr |> filter(code_muni == code, area == area_name) |>
                summarise(grupo = "Bairro inteiro", n_setores = n(), pop = sum(n_total),
                          pct_negros = sum(n_preta_ou_parda) / sum(n_total),
                          pct_brancos = sum(n_branca) / sum(n_total)))
}


# 9. Figures for the press -----------------------------------------------------

## 9.1 Places ------------------------------------------------------------------

#' Typical neighbourhood of one or two municipalities of any size (same chart as
#' figures 16 and 17, which only take the 100k+ cities). `labels` are
#' "Name (UF)" strings.
fig_place_neighbourhood <- function(pd, labels, title, subtitle) {
  d <- pd$munic |>
    mutate(city_label = paste0(name_muni, " (", abbrev_state, ")")) |>
    filter(city_label %in% labels) |>
    left_join(pd$cities |> select(code_muni, rank_D_city = rank_D), by = "code_muni") |>
    mutate(city_label = factor(city_label, levels = labels),
           rank_txt = ifelse(is.na(rank_D_city), "", paste0(" · ", rank_D_city, "º de ", nrow(pd$cities))),
           place = paste0("**", city_label, "**  <span style='color:", mds_colors()$text_muted, "'>D = ",
                          num_br(dissimilarity, 2), rank_txt, "</span>")) |>
    arrange(city_label) |>
    mutate(place = fct_inorder(place))
  rows <- neighbourhood_from_row(d, place)
  plot_neighbourhood(neighbourhood_long(rows), ncol = min(2, length(labels)), composition_label = "Composição\nda cidade") +
    geom_vline(data = rows, aes(xintercept = pct_negros), linetype = "22", colour = mds_colors()$green_dark, linewidth = 0.45) +
    labs_mds(title = title, subtitle = paste(subtitle, "A linha tracejada marca a proporção de negros na cidade."),
             title_width = 100, subtitle_width = 140) +
    theme(strip.text = element_markdown(hjust = 0, size = rel(0.95)))
}

#' D ranking inside a set of municipalities (a metro, a local region), bars
#' filled by the share of negros and `highlight` names in bold. Same look as
#' figure 18 (RMBH).
fig_local_ranking_D <- function(pd, codes, highlight = character(), title, subtitle,
                                caption = source_text(), x_max = NULL) {
  d <- pd$munic |>
    filter(code_muni %in% codes) |>
    mutate(highlight = name_muni %in% highlight,
           lab = paste0(name_muni, " (", abbrev_state, ")"),
           lab_md = ifelse(highlight, paste0("**", lab, "**"), lab),
           lab = fct_reorder(lab, dissimilarity))
  if (is.null(x_max)) x_max <- max(d$dissimilarity) * 1.45
  plot_ranking_by_negros(d, dissimilarity,
                         paste0("D = ", num_br(dissimilarity, 2), "  ·  ", pct_br(percent_preta_ou_parda), " negros"),
                         legend_name = "% de pessoas\nnegras no município", nudge_x = 0.004) +
    scale_x_continuous(labels = lab_num(2), limits = c(0, x_max), breaks = seq(0, 0.4, 0.1), expand = c(0, 0)) +
    labs_mds(title = title, subtitle = subtitle, caption = caption,
             x = "Índice de Dissimilaridade (D)", y = NULL) +
    theme_mapa_da_segregacao(grid = "x") +
    theme(axis.text.y = element_markdown()) +
    legend_inside_bottom_right()
}


## 9.2 States ------------------------------------------------------------------

#' V of the 26 states and the DF, each bar split into the part between
#' municipalities and the part within municipalities (state ranking comment).
fig_states_V <- function(pd) {
  s <- states_indicators(pd) |>
    mutate(lab = fct_reorder(paste0(name_state, " (", abbrev_state, ")"), V))
  d <- s |>
    select(lab, `Dentro dos municípios` = V_within_munis, `Entre municípios do estado` = V_between_munis) |>
    pivot_longer(-lab, names_to = "part", values_to = "value") |>
    mutate(part = factor(part, levels = c("Dentro dos municípios", "Entre municípios do estado")))
  ggplot(d, aes(x = value, y = lab, fill = part)) +
    geom_col(width = 0.7, colour = mds_colors()$outline, linewidth = bar_line(), position = position_stack(reverse = TRUE)) +
    geom_bar_value(data = s, aes(x = V, y = lab, label = num_br(V, 3)), inherit.aes = FALSE, colour = mds_colors()$text) +
    scale_fill_manual(values = c(`Dentro dos municípios` = ramp_segreg()[5], `Entre municípios do estado` = ramp_segreg()[3]),
                      name = NULL) +
    scale_x_continuous(labels = lab_num(2), limits = c(0, max(s$V) * 1.15), expand = c(0, 0)) +
    labs_mds(title = "Minas Gerais, Rio de Janeiro e Espírito Santo lideram a diferença entre as vizinhanças de brancos e negros",
             subtitle = "Razão de Variância (V) de cada estado, separada entre a parte que vem da diferença entre os municípios e a parte que vem de dentro deles",
             x = "Razão de Variância (V)", y = NULL) +
    theme_mapa_da_segregacao(grid = "x") +
    legend_top()
}


## 9.3 Neighbourhoods ----------------------------------------------------------

#' Areas against their reference: one row per area, a bar with the share of the
#' group in the area and a dashed mark at the share in the city (or metro).
#' `x` is the output of area_extremes(). Labels show "Bairro (Cidade)".
fig_area_extremes <- function(x, group = c("branca", "negra"), ref = c("city", "metro"),
                              title, subtitle, show_city = TRUE) {
  group <- match.arg(group); ref <- match.arg(ref)
  fill_col <- if (group == "branca") race_colors()["Brancos"] else race_colors()["Negros"]
  d <- x |>
    mutate(share = if (group == "branca") pct_branca else pct_negra,
           ref_share = if (ref == "metro") (if (group == "branca") B_rm else P_rm)
           else (if (group == "branca") B_city else P_city),
           lab = if (show_city) paste0(area, " (", name_muni, ")") else area,
           lab = fct_reorder(make.unique(lab), share - ref_share),
           value_lab = paste0(pct_br(share), "  (+", num_br(100 * (share - ref_share), 0), " pontos)"))
  ref_txt <- if (ref == "metro") "na RM" else "na cidade"
  ggplot(d, aes(y = lab)) +
    geom_col(aes(x = share), fill = fill_col, width = 0.68, colour = mds_colors()$outline, linewidth = bar_line()) +
    geom_errorbar(aes(xmin = ref_share, xmax = ref_share), width = 0.8, linetype = "22",
                  colour = mds_colors()$green_dark, linewidth = 0.6) +
    geom_bar_value(aes(x = share, label = value_lab), nudge_x = 0.01, colour = mds_colors()$text) +
    scale_x_continuous(labels = lab_pct, limits = c(0, 1.18), breaks = seq(0, 1, 0.25), expand = c(0, 0)) +
    labs_mds(title = title,
             subtitle = paste0(subtitle, " A marca tracejada indica a proporção ", ref_txt, "."),
             x = paste0("% de pessoas ", if (group == "branca") "brancas" else "negras (pretas e pardas)", " no bairro"),
             y = NULL) +
    theme_mapa_da_segregacao(grid = "x")
}


# 10. Export -------------------------------------------------------------------

## 10.1 Saving -----------------------------------------------------------------

#' Save a figure as PNG (mds_config()$png_dpi, via ragg) and SVG in `out_dir`.
#' Returns the PNG path invisibly (handy for knitr::include_graphics()).
save_fig <- function(plot, name, width = 8, height = 5, out_dir = mds_config()$out_dir) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  png_file <- file.path(out_dir, paste0(name, ".png"))
  svg_file <- file.path(out_dir, paste0(name, ".svg"))
  ggsave(png_file, plot, width = width, height = height, dpi = mds_config()$png_dpi,
         device = ragg::agg_png, bg = mds_colors()$bg)
  ggsave(svg_file, plot, width = width, height = height, device = svglite::svglite, bg = mds_colors()$bg)
  message("saved: ", png_file)
  invisible(png_file)
}

#' Save a table as CSV with ";" and decimal comma (opens directly in a
#' Portuguese Excel) and, if {writexl} is installed and xlsx = TRUE, as .xlsx.
save_table <- function(df, name, out_dir = mds_config()$out_dir, xlsx = FALSE) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  csv_file <- file.path(out_dir, paste0(sub("\\.csv$", "", name), ".csv"))
  write_csv2(df, csv_file)
  if (xlsx && requireNamespace("writexl", quietly = TRUE)) {
    writexl::write_xlsx(df, sub("\\.csv$", ".xlsx", csv_file))
  }
  message("saved: ", csv_file)
  invisible(df)
}

#' Output folder of one press demand: <out_dir>/<demand>.
comms_dir <- function(demand, out_dir = mds_config()$out_dir) file.path(out_dir, demand)

#' Save several tables as sheets of one .xlsx (one file per press demand).
save_tables_xlsx <- function(tables, name, out_dir = mds_config()$out_dir) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  file <- file.path(out_dir, paste0(name, ".xlsx"))
  names(tables) <- substr(names(tables), 1, 31)   # Excel sheet-name limit
  writexl::write_xlsx(tables, file)
  message("saved: ", file)
  invisible(file)
}


## 10.2 Registries -------------------------------------------------------------

#' Figures of the Panorama in the order they appear in the report (Dec 4
#' version): file name, function and size (inches).
panorama_figures <- function() {
  tibble::tribble(
    ~name,                         ~fun,                         ~w,  ~h,
    "01_br_mapa_vizinhanca",       fig_br_mapa_vizinhanca,       10,  5.1,
    "02_br_vizinhanca",            fig_br_vizinhanca,            8,   3.6,
    "03_br_decomposicao_V",        fig_br_decomposicao_V,        8,   2.8,
    "04_br_mapas_composicao_V",    fig_br_mapas_composicao_V,    10,  6.2,
    "05_br_duas_camadas",          fig_br_duas_camadas,          9,   6.8,
    "06_rm_ranking_D",             fig_rm_ranking_D,             8,   7,
    "07_rm_regioes_D",             fig_rm_regioes_D,             9,   4.6,
    "08_rm_mamanguape",            fig_mamanguape,               8,   4.2,
    "09_rm_decomposicao_H",        fig_rm_decomposicao_H,        9,   7.6,
    "10_rm_ranking_V",             fig_rm_ranking_V,             8,   7.2,
    "11_rm_V_escalas",             fig_v_escalas,                9,   4.6,
    "12_rm_salvador_vizinhanca",   fig_salvador_vizinhanca,      8,   3.4,
    "13_mun_hist_D",               fig_mun_hist_D,               8,   4.2,
    "14_cap_ranking_D",            fig_cap_ranking_D,            8,   7.2,
    "15_mun_ranking_D",            fig_mun_ranking_D,            10,  4.9,
    "16_caso_condominios",         fig_caso_condominios,         10,  3.9,
    "17_caso_morro_asfalto",       fig_caso_morro_asfalto,       10,  3.9,
    "18_caso_rmbh_entorno",        fig_rmbh_entorno,             8,   6.2
  )
}

#' Tables of the Panorama: file name and function of `pd`.
panorama_tables <- function() {
  tibble::tribble(
    ~name,                              ~fun,
    "tabela_74_RMs",                    table_74_rms,
    "tabela_decomposicao_H_RMSP",       table_decomposicao_H_RMSP,
    "tabela_capitais_D",                \(pd) table_capitals(pd, "D"),
    "tabela_capitais_V",                \(pd) table_capitals(pd, "V"),
    "tabela_estados_V",                 table_states_V,
    "tabela_municipios_10_mais_D",      \(pd) table_cities_extremes(pd, 10, "top"),
    "tabela_municipios_10_menos_D",     \(pd) table_cities_extremes(pd, 10, "bottom"),
    "tabela_decomposicao_V_Brasil",     table_v_decomposition,
    "tabela_V_faixas",                  table_v_classes,
    "tabela_V_porte",                   table_v_by_size
  )
}


#' Save one figure of the Panorama by its registry name (size taken from
#' panorama_figures()) and return the PNG path, e.g. for knitr::include_graphics().
save_panorama_fig <- function(pd, name, out_dir = mds_config()$out_dir) {
  f <- panorama_figures()
  i <- match(name, f$name)
  if (is.na(i)) stop("Unknown figure: ", name)
  save_fig(f$fun[[i]](pd), name, f$w[i], f$h[i], out_dir = out_dir)
}

#' Print a table in a report (knitr::kable), with right-aligned value columns.
kable_mds <- function(df, caption = NULL) {
  is_text <- vapply(df, \(x) is.character(x) && !all(grepl("^[-+]?[0-9.,%]+$|^[0-9]+ / ", x)), logical(1))
  knitr::kable(df, caption = caption, align = ifelse(is_text, "l", "r"))
}


## 10.3 Run --------------------------------------------------------------------

#' Build the data once (unless `pd` is given), then save every figure and table
#' of the Panorama in `out_dir`. Returns `pd` invisibly.
run_panorama <- function(pd = build_panorama_data(), out_dir = mds_config()$out_dir) {
  pwalk(panorama_figures(), function(name, fun, w, h) save_fig(fun(pd), name, w, h, out_dir = out_dir))
  pwalk(panorama_tables(), function(name, fun) save_table(fun(pd), name, out_dir = out_dir))
  message("Done. Figures and tables in: ", normalizePath(out_dir))
  invisible(pd)
}