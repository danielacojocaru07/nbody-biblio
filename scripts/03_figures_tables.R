suppressPackageStartupMessages({
  library(bibliometrix); library(dplyr); library(tidyr); library(ggplot2)
})
set.seed(2026)  # network layouts and clustering are stochastic

get_repo_dir <- function() {
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- tryCatch(rstudioapi::getActiveDocumentContext()$path, error = function(e) "")
    if (nzchar(p)) {
      d <- dirname(p)
      if (basename(d) == "scripts") return(dirname(d))
      return(d)
    }
  }
  wd <- getwd()
  if (basename(wd) == "scripts") return(dirname(wd))
  wd
}

repo_dir <- get_repo_dir()

# repo_dir <- "D:/University/Research Project/bilbiographic_investigation"
fig_dir <- file.path(repo_dir, "site", "figures")
tab_dir <- file.path(repo_dir, "site", "tables")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

load(file.path(repo_dir, "data", "processed", "dataset_final.RData"))  # -> M
stopifnot(exists("M"))

# ------------------------------------------------------------------ helpers
col <- "#2C6E9B"
theme_set(theme_minimal(base_size = 11) +
            theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold")))

# Run one block; report failure without stopping the whole script.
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
save_base <- function(name, expr, w = 9, h = 7) {   # for functions that draw on the active device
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
# Country / institution tags (OpenAlex affiliations are NA by design, see 02_run_analysis.R)
for (f in c("AU1_CO", "AU_CO", "AU_UN")) {
  M <- tryCatch(metaTagExtraction(M, Field = f, sep = ";"),
                error = function(e) { message("metaTagExtraction ", f, " failed: ", conditionMessage(e)); M })
}
# Merged keyword field (author keywords + Keywords Plus), copied into ID for bibliometrix
Mkw <- M
Mkw$ID <- vapply(seq_len(nrow(M)), function(i) {
  k <- unique(split_field(c(M$DE[i], M$ID[i]))); if (length(k)) paste(k, collapse = ";") else NA_character_
}, character(1))

res <- biblioAnalysis(M, sep = ";")
S   <- summary(res, k = 10, pause = FALSE)

# ------------------------------------------------------ 0. check vs the paper
safe("consistency check against the paper", {
  n_authors <- if (!is.null(res$nAuthors)) res$nAuthors else NA
  yrs <- table(M$PY)
  growth <- ((yrs[["2025"]] / yrs[["2015"]])^(1 / 10) - 1) * 100
  chk <- data.frame(
    indicator = c("Documents", "Sources", "Authors", "Author keywords (DE)", "Keywords Plus (ID)",
                  "Avg citations / document", "Avg authors / document", "Documents in 2025",
                  "Annual growth rate 2015-2025 (%)"),
    paper     = c(970, 511, 2738, 2592, 3747, 14.23, 3.34, 12, -10.4),
    computed  = round(c(nrow(M), length(unique(M$SO)), n_authors,
                        length(unique(split_field(M$DE))), length(unique(split_field(M$ID))),
                        mean(M$TC, na.rm = TRUE), mean(lengths(strsplit(M$AU, ";"))),
                        as.integer(yrs["2025"]), growth), 2))
  chk$match <- ifelse(abs(chk$paper - chk$computed) < 0.06 * pmax(1, abs(chk$paper)) , "ok", "DIFF")
  print(chk); write_tab(chk, "tab_check_vs_paper")
})

# ------------------------------------------------------------- tables (summary)
safe("summary tables", {
  for (nm in c("MainInformationDF", "AnnualProduction", "MostProdAuthors", "MostProdCountries",
               "TCperCountries", "MostRelSources", "MostRelKeywords", "MostCitedPapers"))
    if (is.data.frame(S[[nm]])) write_tab(S[[nm]], paste0("tab_", nm))
})

# ------------------------------------------ Fig 2: annual scientific production
safe("fig02 annual production", {
  yr <- as.data.frame(table(Year = M$PY), stringsAsFactors = FALSE) |> mutate(Year = as.integer(Year))
  write_tab(yr, "tab_annual_production")
  p <- ggplot(yr, aes(Year, Freq)) +
    geom_line(data = filter(yr, Year <= 2024), colour = col, linewidth = 0.9) +
    geom_line(data = filter(yr, Year >= 2024), colour = col, linewidth = 0.9, linetype = "dashed") +
    geom_point(colour = col, size = 2) +
    geom_text(aes(label = Freq), vjust = -0.9, size = 3) +
    scale_x_continuous(breaks = yr$Year) +
    labs(title = "Annual scientific production", x = NULL, y = "Documents",
         caption = "2025 is an incomplete year (dashed segment).") +
    expand_limits(y = max(yr$Freq) * 1.1)
  save_gg(p, "fig02_annual_production")
})

# ------------------------- extra: document types and citations per publication year
safe("document types", {
  dt <- as.data.frame(table(`Document type` = M$DT), stringsAsFactors = FALSE) |> arrange(desc(Freq))
  write_tab(dt, "tab_document_types")
  save_gg(lollipop(dt, "Document type", "Freq", "Document types", "Documents"), "figA_document_types")
})
safe("citations per publication year", {
  cy <- M |> group_by(Year = PY) |>
    summarise(Documents = n(), MeanTC = mean(TC, na.rm = TRUE), .groups = "drop")
  write_tab(cy, "tab_citations_by_year")
  p <- ggplot(cy, aes(Year, MeanTC)) + geom_col(fill = col) +
    scale_x_continuous(breaks = cy$Year) +
    labs(title = "Mean total citations per document, by publication year", x = NULL, y = "Citations")
  save_gg(p, "figB_citations_by_year")
})

# ------------------------------------------ Fig 3: sources' production over time
safe("fig03 sources production", {
  SG <- sourceGrowth(M, top = 5, cdf = TRUE)
  write_tab(SG, "tab_sources_growth")
  long <- pivot_longer(SG, -Year, names_to = "Source", values_to = "Cumulative")
  p <- ggplot(long, aes(Year, Cumulative, colour = Source)) + geom_line(linewidth = 0.9) +
    labs(title = "Sources' production over time (cumulative)", x = NULL, y = "Documents") +
    theme(legend.position = "bottom", legend.direction = "vertical")
  save_gg(p, "fig03_sources_production", h = 5.5)
})

# ------------------------------------ Fig 4: sources' local impact (h-index)
safe("fig04 sources h-index", {
  top_src <- names(sort(table(M$SO), decreasing = TRUE))[1:50]
  H <- need(Hindex(M, field = "source", elements = top_src, sep = ";", years = Inf)$H, "Hindex$H")
  H <- H |> arrange(desc(h_index)) |> slice_head(n = 10)
  write_tab(H, "tab_sources_hindex")
  save_gg(lollipop(H, "Element", "h_index", "Sources' local impact (h-index)", "h-index"),
          "fig04_sources_hindex", w = 8)
})

# -------------------------------------------------- Fig 5: country production
safe("fig05 country map", {
  mw <- mapworld(M)
  write_tab(as.data.frame(mw$tab), "tab_country_production")
  save_gg(need(mw$g, "mapworld$g"), "fig05_country_production", w = 9, h = 5)
})
safe("top affiliations", {
  aff <- sort(table(unlist(lapply(strsplit(na.omit(M$AU_UN), ";"), function(x) unique(trimws(x))))),
              decreasing = TRUE)
  write_tab(head(as.data.frame(aff, stringsAsFactors = FALSE) |> setNames(c("Affiliation", "Documents")), 20),
            "tab_top_affiliations")
})

# ----------------------------------------- Fig 6: most locally cited references
safe("fig06 local references", {
  CR <- citations(M, field = "article", sep = ";")
  cr <- as.data.frame(need(CR$Cited, "citations()$Cited"), stringsAsFactors = FALSE)
  names(cr) <- c("Reference", "Citations")
  cr <- cr |> arrange(desc(Citations)) |> slice_head(n = 10)
  write_tab(cr, "tab_local_references")
  cr$Reference <- substr(cr$Reference, 1, 60)
  save_gg(lollipop(cr, "Reference", "Citations", "Most locally cited references", "Local citations"),
          "fig06_local_references", w = 9)
})

# ------------------------------------------------- Fig 7: co-citation network
safe("fig07 co-citation network", {
  NM <- biblioNetwork(M, analysis = "co-citation", network = "references", sep = ";")
  save_base("fig07_cocitation_network",
            net <- networkPlot(NM, n = 50, Title = "Co-citation network", type = "fruchterman",
                               size = TRUE, remove.multiple = FALSE, labelsize = 0.7))
  if (!is.null(net$cluster_res)) write_tab(net$cluster_res, "tab_cocitation_clusters")
})

# --------------------------------- Fig 8: keyword co-occurrence network + centrality
safe("fig08 keyword network", {
  NM <- biblioNetwork(Mkw, analysis = "co-occurrences", network = "keywords", sep = ";")
  save_base("fig08_keyword_network",
            net <- networkPlot(NM, normalize = "association", n = 60, Title = "Keyword co-occurrences",
                               type = "auto", size = 5, edgesize = 5, labelsize = 0.7))
  if (!is.null(net$cluster_res)) write_tab(net$cluster_res, "tab_keyword_network_centrality")
  kw <- sort(table(split_field(Mkw$ID)), decreasing = TRUE)
  write_tab(head(as.data.frame(kw, stringsAsFactors = FALSE) |> setNames(c("Keyword", "Occurrences")), 30),
            "tab_keyword_frequency")
})

# ----------------------------------------------------------- Fig 9: thematic map
safe("fig09 thematic map", {
  tm <- thematicMap(Mkw, field = "ID", n = 250, minfreq = 5, stemming = FALSE,
                    size = 0.5, n.labels = 3, repel = TRUE)
  save_gg(need(tm$map, "thematicMap$map"), "fig09_thematic_map", w = 8, h = 6.5)
  if (is.data.frame(tm$clusters)) write_tab(tm$clusters, "tab_thematic_clusters")
})

# ---------------------------------------------------- Fig 10: MCA of keywords
safe("fig10 MCA", {
  CS <- conceptualStructure(Mkw, field = "ID", method = "MCA", minDegree = 5, clust = "auto",
                            k.max = 5, stemming = FALSE, labelsize = 8, documents = 10, graph = FALSE)
  save_base("fig10_mca", print(need(CS$graph_terms, "conceptualStructure$graph_terms")))
})

# -------------------------------------------------------- Fig 11: trend topics
safe("fig11 trend topics", {
  fy <- fieldByYear(Mkw, field = "ID", timespan = c(2015, 2025), min.freq = 5, n.items = 3,
                    labelsize = 0.8, graph = FALSE)
  if (is.data.frame(fy$df)) write_tab(fy$df, "tab_trend_topics")
  save_gg(need(fy$graph, "fieldByYear$graph"), "fig11_trend_topics", w = 8, h = 7)
})

# --------------------------------------------------------------- environment
writeLines(c(capture.output(sessionInfo()), "",
             paste("bibliometrix", as.character(packageVersion("bibliometrix")))),
           file.path(tab_dir, "session_info.txt"))
message("Done. Figures: ", fig_dir, "  Tables: ", tab_dir)