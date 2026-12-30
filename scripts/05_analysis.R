# Run from the repository root, after 04_build.R
suppressPackageStartupMessages({
  library(bibliometrix); library(dplyr); library(tidyr); library(ggplot2)
})
set.seed(2026)  # network layouts and clustering are stochastic

fig_dir <- "site/figures"
tab_dir <- "site/tables"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)
source("scripts/tikz_export.R")  # data for the TikZ/pgfplots figures (tikz/data)

load("data/processed/dataset_final.RData")  # -> M
stopifnot(exists("M"))

# keep only the most frequent nodes before plotting (saves several GB of memory)
top_nodes <- function(NM, k = 500) {
  i <- order(Matrix::diag(NM), decreasing = TRUE)[seq_len(min(k, nrow(NM)))]
  NM[i, i]
}

# ------------------------------------------------------------------ helpers
col <- "#2C6E9B"
theme_set(theme_minimal(base_size = 11) +
            theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold")))

safe <- function(label, expr) {
  ok <- tryCatch({ force(expr); TRUE },
                 error = function(e) { message("[FAILED] ", label, ": ", conditionMessage(e)); FALSE })
  if (ok) message("[ok]     ", label)
  invisible(ok)
}
need <- function(x, what) if (is.null(x)) stop(what, " not returned by this bibliometrix version") else x

write_tab <- function(d, name)
  write.csv(d, file.path(tab_dir, paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
save_gg <- function(p, name, w = 7, h = 4.5)
  ggsave(file.path(fig_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
save_base <- function(name, expr, w = 9, h = 7) {
  png(file.path(fig_dir, paste0(name, ".png")), width = w, height = h, units = "in", res = 300, bg = "white")
  on.exit(dev.off()); force(expr)
}
split_field <- function(x, sep = ";") {
  v <- trimws(unlist(strsplit(na.omit(x), sep, fixed = TRUE))); v[v != ""]
}
lollipop <- function(d, label, value, title, xlab) {
  d <- d[order(d[[value]]), ]; d[[label]] <- factor(d[[label]], levels = d[[label]])
  ggplot(d, aes(.data[[value]], .data[[label]])) +
    geom_segment(aes(x = 0, xend = .data[[value]], yend = .data[[label]]), colour = "grey70") +
    geom_point(colour = col, size = 3) + labs(title = title, x = xlab, y = NULL)
}

# --------------------------------------------- derived fields used by the maps
for (f in c("AU1_CO", "AU_CO", "AU_UN")) {
  M <- tryCatch(metaTagExtraction(M, Field = f, sep = ";"),
                error = function(e) { message("metaTagExtraction ", f, " failed: ", conditionMessage(e)); M })
}
Mkw <- M
Mkw$ID <- vapply(seq_len(nrow(M)), function(i) {
  k <- unique(split_field(c(M$DE[i], M$ID[i]))); if (length(k)) paste(k, collapse = ";") else NA_character_
}, character(1))

res <- biblioAnalysis(M, sep = ";")
S   <- summary(res, k = 10, pause = FALSE)

# ------------------------------------------------------------- tables (summary)
safe("summary tables", {
  for (nm in c("MainInformationDF", "AnnualProduction", "MostProdAuthors", "MostProdCountries",
               "TCperCountries", "MostRelSources", "MostRelKeywords", "MostCitedPapers"))
    if (is.data.frame(S[[nm]])) write_tab(S[[nm]], paste0("tab_", nm))
})

# ------------------------------------------ Fig 1: annual scientific production
safe("fig01 annual production", {
  yr <- as.data.frame(table(Year = M$PY), stringsAsFactors = FALSE) |> mutate(Year = as.integer(Year))
  write_tab(yr, "tab_annual_production")
  tikz_write(yr, "fig01_annual")
  p <- ggplot(yr, aes(Year, Freq)) +
    geom_line(data = filter(yr, Year <= 2024), colour = col, linewidth = 0.9) +
    geom_line(data = filter(yr, Year >= 2024), colour = col, linewidth = 0.9, linetype = "dashed") +
    geom_point(colour = col, size = 2) +
    geom_text(aes(label = Freq), vjust = -0.9, size = 3) +
    scale_x_continuous(breaks = yr$Year) +
    labs(title = "Annual scientific production", x = NULL, y = "Documents") +
    expand_limits(y = max(yr$Freq) * 1.1)
  save_gg(p, "fig01_annual_production")
})

# ------------------------------------------------------- Fig 2: document types
safe("fig02 document types", {
  dt_raw <- as.data.frame(table(M$DT), stringsAsFactors = FALSE)
  names(dt_raw) <- c("Document_type", "Freq")
  
  dt <- dt_raw |>
    dplyr::filter(!is.na(Document_type), nzchar(trimws(Document_type))) |>
    dplyr::arrange(dplyr::desc(Freq))
  
  write_tab(dt, "tab_document_types")
  tikz_ranked(dt, "Document_type", "Freq", "fig02_doctypes")
  
  labels_vec <- substr(trimws(dt$Document_type), 1, 45)
  dt_plot <- dt |>
    dplyr::mutate(
      doc_type_clean = factor(labels_vec, levels = rev(labels_vec))
    )
  
  p <- ggplot2::ggplot(dt_plot, ggplot2::aes(x = Freq, y = doc_type_clean)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = 0, xend = Freq, y = doc_type_clean, yend = doc_type_clean),
      colour = "grey70",
      linewidth = 0.8
    ) +
    ggplot2::geom_point(colour = col, size = 3) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::labs(title = "Document types", x = "Documents", y = NULL)
  
  save_gg(p, "fig02_document_types", w = 8, h = 4.8)
})

# ---------------------------------------- Fig 3: citations per publication year
safe("fig03 citations per publication year", {
  cy <- M |> group_by(Year = PY) |>
    summarise(Documents = n(), MeanTC = mean(TC, na.rm = TRUE), .groups = "drop")
  write_tab(cy, "tab_citations_by_year")
  tikz_write(cy, "fig03_citations")
  p <- ggplot(cy, aes(Year, MeanTC)) + geom_col(fill = col) +
    scale_x_continuous(breaks = cy$Year) +
    labs(title = "Mean total citations per document, by publication year", x = NULL, y = "Citations")
  save_gg(p, "fig03_citations_by_year")
})

# ------------------------------------------ Fig 4: sources' production over time
safe("fig04 sources production", {
  SG <- sourceGrowth(M, top = 5, cdf = TRUE)
  write_tab(SG, "tab_sources_growth")
  tikz_series(SG, "fig04_sources")
  long <- pivot_longer(SG, -Year, names_to = "Source", values_to = "Cumulative")
  p <- ggplot(long, aes(Year, Cumulative, colour = Source)) + geom_line(linewidth = 0.9) +
    labs(title = "Sources' production over time (cumulative)", x = NULL, y = "Documents") +
    theme(legend.position = "bottom", legend.direction = "vertical")
  save_gg(p, "fig04_sources_production", h = 5.5)
})

# ------------------------------------ Fig 5: sources' local impact (h-index)
safe("fig05 sources h-index", {
  top_src <- names(sort(table(M$SO), decreasing = TRUE))[1:50]
  H <- need(Hindex(M, field = "source", elements = top_src, sep = ";", years = Inf)$H, "Hindex$H")
  H <- H |> arrange(desc(h_index)) |> slice_head(n = 10)
  write_tab(H, "tab_sources_hindex")
  tikz_ranked(H, "Element", "h_index", "fig05_hindex")
  save_gg(lollipop(H, "Element", "h_index", "Sources' local impact (h-index)", "h-index"),
          "fig05_sources_hindex", w = 8)
})

# -------------------------------------------------- Fig 6: country production
safe("fig06 country map", {
  # Extract country counts from AU_CO (fallback to summary table if AU_CO is missing)
  if ("AU_CO" %in% names(M) && any(!is.na(M$AU_CO) & nzchar(trimws(M$AU_CO)))) {
    co_vec <- unlist(lapply(strsplit(na.omit(M$AU_CO), ";", fixed = TRUE), function(x) {
      vals <- unique(trimws(toupper(x)))
      vals[nzchar(vals)]
    }))
    ctry_df <- as.data.frame(table(Country = co_vec), stringsAsFactors = FALSE) |>
      dplyr::rename(Documents = Freq) |>
      dplyr::arrange(dplyr::desc(Documents))
  } else if (is.data.frame(S$MostProdCountries)) {
    ctry_df <- S$MostProdCountries
    names(ctry_df)[1:2] <- c("Country", "Documents")
    ctry_df$Country <- trimws(toupper(ctry_df$Country))
  } else {
    stop("No country data available in M$AU_CO or S$MostProdCountries")
  }
  
  write_tab(ctry_df, "tab_country_production")
  
  if (!requireNamespace("maps", quietly = TRUE)) {
    stop("Package 'maps' is required to draw the world map (install.packages('maps'))")
  }
  
  world_map <- ggplot2::map_data("world") |>
    dplyr::mutate(region_upper = toupper(region))
  
  # Harmonize common country labels between bibliometrix and maps::map_data("world")
  recode_map <- c(
    "USA" = "USA",
    "UNITED STATES" = "USA",
    "UK" = "UK",
    "UNITED KINGDOM" = "UK",
    "RUSSIAN FEDERATION" = "RUSSIA",
    "KOREA" = "SOUTH KOREA",
    "REPUBLIC OF KOREA" = "SOUTH KOREA",
    "CHINA" = "CHINA",
    "PEOPLES R CHINA" = "CHINA"
  )
  
  plot_df <- ctry_df |>
    dplyr::mutate(
      map_region = dplyr::recode(Country, !!!recode_map, .default = Country)
    )
  
  map_joined <- dplyr::left_join(
    world_map,
    plot_df,
    by = c("region_upper" = "map_region")
  )
  tikz_choropleth(map_joined, "fig06_map")
  
  p <- ggplot2::ggplot(map_joined, ggplot2::aes(long, lat, group = group, fill = Documents)) +
    ggplot2::geom_polygon(colour = "grey75", linewidth = 0.2) +
    ggplot2::scale_fill_gradient(
      low = "#DCEAF5",
      high = col,
      na.value = "grey95",
      name = "Documents"
    ) +
    ggplot2::coord_quickmap() +
    ggplot2::labs(
      title = "Country scientific production",
      x = NULL,
      y = NULL
    ) +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank()
    )
  
  save_gg(p, "fig06_country_production", w = 9, h = 5)
})

safe("top affiliations", {
  a <- unlist(lapply(strsplit(na.omit(M$AU_UN), ";", fixed = TRUE), function(x) unique(trimws(x))))
  t <- sort(table(a[!a %in% c("", "NOTREPORTED", "NOTDECLARED")]), decreasing = TRUE)
  write_tab(head(as.data.frame(t, stringsAsFactors = FALSE) |> setNames(c("Affiliation", "Documents")), 15),
            "tab_top_affiliations")
})

# ----------------------------------------- Fig 7: most locally cited references
safe("fig07 local references", {
  CR <- citations(M, field = "article", sep = ";")
  cr <- as.data.frame(need(CR$Cited, "citations()$Cited"), stringsAsFactors = FALSE)
  names(cr) <- c("Reference", "Citations")
  cr <- cr |> arrange(desc(Citations)) |> slice_head(n = 10)
  write_tab(cr, "tab_local_references")
  tikz_ranked(cr, "Reference", "Citations", "fig07_references")
  cr$Reference <- substr(cr$Reference, 1, 60)
  save_gg(lollipop(cr, "Reference", "Citations", "Most locally cited references", "Local citations"),
          "fig07_local_references", w = 9)
})

# Same work is cited in several string formats, so also count by first author + year
safe("local references by author-year", {
  keys <- lapply(strsplit(M$CR, ";", fixed = TRUE), function(x) {
    k <- regmatches(toupper(trimws(x)), regexpr("^[^,]+, (19|20)[0-9]{2}(?=,|$)", toupper(trimws(x)), perl = TRUE))
    unique(k)
  })
  t <- sort(table(unlist(keys)), decreasing = TRUE)
  write_tab(head(as.data.frame(t, stringsAsFactors = FALSE) |> setNames(c("Author_Year", "Documents")), 20),
            "tab_local_refs_author_year")
})

# ------------------------------------------------- Fig 8: co-citation network
safe("fig08 cocitation network", {
  NM <- top_nodes(biblioNetwork(M, analysis = "co-citation", network = "references", sep = ";"))
  net <- NULL
  save_base("fig08_cocitation_network", {
    par(mar = c(1, 1, 2.5, 1))
    net <<- networkPlot(
      NM,
      n = 25,
      Title = "Co-citation network",
      type = "fruchterman",
      cluster = "walktrap",
      community.repulsion = 0.2,
      size = 5,
      size.cex = TRUE,
      edgesize = 1.5,
      remove.multiple = TRUE,
      noloops = TRUE,
      label = TRUE,
      label.n = 15,
      labelsize = 0.7,
      label.color = TRUE
    )
  }, w = 11, h = 8)
  if (!is.null(net$cluster_res)) write_tab(net$cluster_res, "tab_cocitation_clusters")
  tikz_network(net, "fig08_cocitation")
})

# --------------------------------- Fig 9: keyword co-occurrence network + centrality
safe("fig09 keyword network", {
  NM <- biblioNetwork(Mkw, analysis = "co-occurrences", network = "keywords", sep = ";")
  net <- NULL
  save_base("fig09_keyword_network", {
    par(mar = c(1, 1, 2.5, 1))
    net <<- networkPlot(
      NM,
      normalize = "association",
      n = 30,
      Title = "Keyword co-occurrences",
      type = "fruchterman",
      community.repulsion = 0.25,
      size = 5,
      size.cex = TRUE,
      edgesize = 1.5,
      remove.multiple = TRUE,
      noloops = TRUE,
      label = TRUE,
      label.n = 15,
      labelsize = 0.7,
      label.color = TRUE
    )
  }, w = 11, h = 8)
  if (!is.null(net$cluster_res)) write_tab(net$cluster_res, "tab_keyword_network_centrality")
  tikz_network(net, "fig09_keywords")
  kw <- sort(table(split_field(Mkw$ID)), decreasing = TRUE)
  write_tab(head(as.data.frame(kw, stringsAsFactors = FALSE) |> setNames(c("Keyword", "Occurrences")), 30),
            "tab_keyword_frequency")
})

# ---------------------------------------------------------- Fig 10: thematic map
safe("fig10 thematic map", {
  tm <- thematicMap(Mkw, field = "ID", n = 250, minfreq = 5, stemming = FALSE,
                    size = 0.5, n.labels = 2, repel = TRUE)
  p <- need(tm$map, "thematicMap$map") +
    theme(
      plot.margin = margin(12, 16, 12, 12)
    )
  
  # Tighten ggrepel / label layers if present so boxes collide less
  for (i in seq_along(p$layers)) {
    lyr <- p$layers[[i]]
    if (inherits(lyr$geom, "GeomLabelRepel") || inherits(lyr$geom, "GeomTextRepel")) {
      p$layers[[i]]$aes_params$size <- 2.8
      p$layers[[i]]$geom_params$box.padding <- 0.45
      p$layers[[i]]$geom_params$point.padding <- 0.35
      p$layers[[i]]$geom_params$max.overlaps <- Inf
    }
  }
  
  save_gg(p, "fig10_thematic_map", w = 9.5, h = 7.5)
  if (is.data.frame(tm$clusters)) write_tab(tm$clusters, "tab_thematic_clusters")
  tikz_thematic(tm$clusters, "fig10_thematic")
})

# --------------------------------------------------- Fig 11: MCA of keywords
safe("fig11 MCA", {
  CS <- conceptualStructure(Mkw, field = "ID", method = "MCA", minDegree = 5, clust = "auto",
                            k.max = 5, stemming = FALSE, labelsize = 8, documents = 10, graph = FALSE)
  save_base("fig11_mca", print(need(CS$graph_terms, "conceptualStructure$graph_terms")))
  tikz_factorial(CS, "fig11_mca")
})

# ------------------------------------------------------- Fig 12: trend topics
safe("fig12 trend topics", {
  fy <- fieldByYear(Mkw, field = "ID", timespan = c(2015, 2024), min.freq = 5, n.items = 3,
                    labelsize = 0.8, graph = FALSE)
  if (is.data.frame(fy$df)) write_tab(fy$df, "tab_trend_topics")
  tikz_dotrange(need(fy$df_graph, "fieldByYear$df_graph"), "fig12_trends")
  save_gg(need(fy$graph, "fieldByYear$graph"), "fig12_trend_topics", w = 8, h = 7)
})

# --------------------------------------------------------------- environment
writeLines(c(capture.output(sessionInfo()), "",
             paste("bibliometrix", as.character(packageVersion("bibliometrix")))),
           file.path(tab_dir, "session_info.txt"))
message("Done. Figures: ", fig_dir, "  Tables: ", tab_dir)
