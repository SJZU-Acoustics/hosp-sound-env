# =============================================================================
# Fig 1a -- Number of reports assigned to each country.
# The counts are always written to intermediate/fig1a_country_counts.csv. The
# 178 mm map panel is drawn when the base map is present in data/basemap/ (see
# the README there): the standard world map of the Ministry of Natural Resources
# of China, GS(2020)4403, whose paths are coloured by the number of reports.
# The panel also needs Python 3 with PyMuPDF, Ghostscript, rsvg-convert and
# pdftoppm. Set the environment variable PYTHON to choose the interpreter.
# =============================================================================
suppressPackageStartupMessages({
  library(ggplot2)
  library(xml2)
})

code <- "code/figures"
art <- "output/figures"
source_map <- "data/basemap/GS-2020-4403-EPS.zip"
dir.create(art, showWarnings = FALSE, recursive = TRUE)
temp <- tempfile("fig1a-")
dir.create(temp)

build_panel <- function() {
  on.exit(unlink(temp, recursive = TRUE), add = TRUE)
  records <- read.csv("intermediate/data/study_master.csv",
                      colClasses = "character", check.names = FALSE, na.strings = "")
  stopifnot(!anyDuplicated(records$study_id), !anyNA(records$country))
  countries <- strsplit(records$country, ";", fixed = TRUE)
  credits <- lapply(countries, function(x) unique(trimws(x[x != "unknown"])))
  counts <- sort(table(unlist(credits)), decreasing = TRUE)
  grouped <- read.csv("intermediate/01_country_counts.csv")
  reported <- table(records$country)
  stopifnot(setequal(names(reported), grouped$country),
            all(as.integer(reported[grouped$country]) == grouped$n))
  stopifnot(nrow(records) == 686L, length(counts) == 54L, sum(counts) == 688L,
            sum(lengths(credits) == 0L) == 2L, sum(lengths(credits) == 2L) == 4L,
            counts[["China"]] == 117L, counts[["USA"]] == 185L,
            sum(records$area_within_china == "Taiwan, China", na.rm = TRUE) == 11L,
            sum(records$area_within_china == "Hong Kong SAR, China", na.rm = TRUE) == 3L)
  bins <- c("0", "1", "2–4", "5–9", "10–24", "25–49", "≥50")
  palette <- setNames(c("#E3E5E5", "#D5E8F4", "#B1D2E7", "#87B9D8",
                        "#5499C2", "#237CAC", "#005986"), bins)
  count_bin <- function(x) as.character(cut(x, breaks = c(-1, 0, 1, 4, 9, 24, 49, Inf),
                                             labels = bins))
  annex <- data.frame(country = names(counts), reports = as.integer(counts),
                      legend_class = count_bin(as.integer(counts)))
  annex <- annex[order(-annex$reports, annex$country), ]
  key <- read.csv(file.path(code, "fig1a/country_features.csv"), colClasses = "character")
  stopifnot(!anyDuplicated(key$country), setequal(key$country, annex$country))
  annex$country_zh <- key$country_zh[match(annex$country, key$country)]
  annex <- annex[c("country", "country_zh", "reports", "legend_class")]
  write.csv(annex, "intermediate/fig1a_country_counts.csv", row.names = FALSE, fileEncoding = "UTF-8")
  if (!file.exists(source_map)) {
    message("  base map not found in data/basemap/: the map panel is not drawn")
    return(invisible(NULL))
  }
  features <- function(ranges) {
    unlist(lapply(strsplit(ranges, " ", fixed = TRUE)[[1]], function(token) {
      ends <- as.integer(strsplit(token, "-", fixed = TRUE)[[1]])
      seq.int(ends[1], tail(ends, 1))
    }))
  }
  assignment <- do.call(rbind, lapply(seq_len(nrow(key)), function(i) {
    data.frame(id = features(key$source_feature_ids[i]), country = key$country[i])
  }))
  # The base map uses one fill for these two labelled places. Each has one
  # report. Preserve the source artwork and check that a shared fill stays valid.
  shared <- assignment[duplicated(assignment$id) | duplicated(assignment$id, fromLast = TRUE), ]
  stopifnot(all(shared$id == 479L), setequal(shared$country, c("Israel", "Palestine")))
  assignment$bin <- annex$legend_class[match(assignment$country, annex$country)]
  stopifnot(length(unique(assignment$bin[assignment$id == 479L])) == 1L)

  cartography <- file.path(temp, "base.svg")
  python <- Sys.getenv("PYTHON", "python3")
  status <- system2(python, shQuote(c(file.path(code, "fig1a/extract_map.py"), source_map, cartography)))
  stopifnot(status == 0L)
  map <- read_xml(cartography)
  shapes <- xml_children(map)
  source_class <- xml_attr(shapes, "class")
  ids <- as.integer(sub("feature-", "", xml_attr(shapes, "id")))
  stopifnot(all(assignment$id %in% ids[source_class == "land"]))
  fills <- c(land = palette[["0"]], water = "#F8FAFB", lake = "#F8FAFB",
             islet = "#89959B", ice = "none", coast = "none", boundary = "none",
             'source-white' = "white")
  strokes <- c(water = "none", lake = "#A4B0B6", islet = "#89959B", ice = "#A4B0B6",
               coast = "#84929A", boundary = "#5D6972", land = "#84929A",
               'source-white' = "none")
  fill <- unname(fills[source_class])
  joined <- match(ids, assignment$id)
  fill[!is.na(joined)] <- palette[assignment$bin[joined[!is.na(joined)]]]
  xml_set_attr(shapes, "fill", fill)
  # The source fill-only shapes stay fill-only. Preserve every source line,
  # including separate maritime markings and solid/dashed boundary styles.
  had_stroke <- !is.na(xml_attr(shapes, "stroke-width"))
  xml_set_attr(shapes[had_stroke], "stroke", unname(strokes[source_class[had_stroke]]))

  width_pt <- 178 * 72 / 25.4
  map_width <- width_pt - 8
  map_height <- map_width * 1035 / 1644
  height_pt <- 15 + map_height + 42
  legend_y <- height_pt - 25
  key_x <- c(165, 193, 221, 254, 287, 329, 371)
  keys <- data.frame(x = key_x, label = bins, colour = unname(palette))
  # Text and legend sizes are in print points. Device coordinates use a
  # top-left origin for the map and a bottom-left origin for ggplot labels.
  size_pt <- function(x) x / ggplot2::.pt
  canvas <- ggplot() +
    annotate("text", x = 4, y = height_pt - 7, label = "a", family = "Helvetica",
             fontface = "bold", size = size_pt(11), hjust = 0) +
    annotate("text", x = key_x[1] - 13, y = height_pt - legend_y,
             label = "Reports", family = "Helvetica", size = size_pt(9), hjust = 1) +
    geom_rect(data = keys, aes(xmin = x - 8, xmax = x, fill = I(colour)),
              ymin = height_pt - legend_y - 3.8, ymax = height_pt - legend_y + 3.8,
              colour = "#84929A", linewidth = 0.1) +
    geom_text(data = keys, aes(x = x + 2.6, label = label), y = height_pt - legend_y,
              size = size_pt(8.4), family = "Helvetica", hjust = 0) +
    annotate("text", x = width_pt / 2, y = 8, hjust = .5,
             label = "Base map: Ministry of Natural Resources of China, GS(2020)4403.",
             size = size_pt(8), family = "Helvetica", colour = "#44525B") +
    coord_cartesian(xlim = c(0, width_pt), ylim = c(0, height_pt), expand = FALSE) +
    theme_void() + theme(plot.margin = margin(0, 0, 0, 0),
                         plot.background = element_rect(fill = "white", colour = NA))
  canvas_path <- file.path(temp, "panel.svg")
  ggsave(canvas_path, canvas, device = svglite::svglite,
         width = width_pt / 72, height = height_pt / 72, units = "in", bg = "white")
  frame <- read_xml(canvas_path)
  xml_set_attrs(map, c(x = "4", y = "14", width = as.character(map_width),
                       height = as.character(map_height), viewBox = "-2 47 1644 1035"))
  xml_add_child(frame, map)
  write_xml(frame, canvas_path)
  pdf <- file.path(art, "fig1a_geography.pdf")
  status <- system2("rsvg-convert", shQuote(c("--format=pdf", "--output", pdf, canvas_path)))
  stopifnot(status == 0L)
  png_base <- file.path(art, "fig1a_geography")
  status <- system2("pdftoppm", shQuote(c("-r", "600", "-singlefile", "-png", pdf, png_base)))
  stopifnot(status == 0L)
}
build_panel()
