# Helpers that save the data behind every figure for the TikZ/pgfplots templates.
# Sourced by 05_analysis.R; the .tex files in tikz/ only read what is written here.
# All tables are tab separated, so labels may contain commas.

tikz_dir <- "tikz/data"
dir.create(tikz_dir, showWarnings = FALSE, recursive = TRUE)

tex_escape <- function(x) {
  x <- gsub("\\\\", " ", as.character(x))
  x <- gsub("([&%$#_{}])", "\\\\\\1", x)
  gsub("[~^]", " ", x)
}

tikz_write <- function(d, name) {
  write.table(d, file.path(tikz_dir, paste0(name, ".tsv")), sep = "\t",
              quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
}

# TeX macros for values that are not columns (axis names, origins, legends)
tikz_meta <- function(name, ...) {
  v <- list(...)
  writeLines(sprintf("\\def\\%s{%s}", names(v), unlist(v)),
             file.path(tikz_dir, paste0(name, ".tex")), useBytes = TRUE)
}

# Greedy label placement on a canvas of w x h cm (x, y already in cm).
# Labels are tried in priority order; one that cannot be placed without covering
# another label or a marker gets show = FALSE.
place_labels <- function(x, y, label, w, h, r = rep(0.08, length(x)),
                         priority = seq_along(x), char_w = 0.125, line_h = 0.30,
                         force = FALSE) {
  n <- length(x)
  lines <- strsplit(label, "|", fixed = TRUE)
  bw <- vapply(lines, function(s) max(nchar(s)) * char_w, 0)
  bh <- lengths(lines) * line_h
  lx <- x; ly <- y; show <- rep(FALSE, n)
  boxes <- matrix(numeric(0), 0, 4)
  marks <- cbind(x - r, y - r, x + r, y + r)
  area <- function(a, m) {
    if (!nrow(m)) return(0)
    sum(pmax(0, pmin(a[3], m[, 3]) - pmax(a[1], m[, 1])) *
        pmax(0, pmin(a[4], m[, 4]) - pmax(a[2], m[, 2])))
  }
  for (i in order(priority)) {
    cand <- NULL
    for (gap in c(0.04, 0.35, 0.75, 1.2)) {
      dx <- r[i] + bw[i] / 2 + gap; dy <- r[i] + bh[i] / 2 + gap
      cand <- rbind(cand, cbind(c(0, 0, dx, -dx, dx, -dx, dx, -dx),
                                c(dy, -dy, 0, 0, dy, dy, -dy, -dy)))
    }
    cost <- apply(cand, 1, function(d) {
      cx <- min(max(x[i] + d[1], bw[i] / 2), w - bw[i] / 2)
      cy <- min(max(y[i] + d[2], bh[i] / 2), h - bh[i] / 2)
      a <- c(cx - bw[i] / 2, cy - bh[i] / 2, cx + bw[i] / 2, cy + bh[i] / 2)
      area(a, boxes) * 10 + area(a, marks[-i, , drop = FALSE])
    })
    k <- if (any(cost < 0.005)) which(cost < 0.005)[1] else which.min(cost)
    if (cost[k] < 0.005 || force) {
      lx[i] <- min(max(x[i] + cand[k, 1], bw[i] / 2), w - bw[i] / 2)
      ly[i] <- min(max(y[i] + cand[k, 2], bh[i] / 2), h - bh[i] / 2)
      show[i] <- TRUE
      boxes <- rbind(boxes, c(lx[i] - bw[i] / 2, ly[i] - bh[i] / 2,
                              lx[i] + bw[i] / 2, ly[i] + bh[i] / 2))
    }
  }
  data.frame(lx = round(lx, 3), ly = round(ly, 3), show = show)
}

rescale_cm <- function(v, size, pad = 0.5) {
  round(pad + (v - min(v)) / diff(range(v)) * (size - 2 * pad), 3)
}

# Segments as a pgfplots table: a blank line between them ("empty line=jump")
tikz_paths <- function(list_of_xy, name) {
  f <- file(file.path(tikz_dir, paste0(name, ".tsv")), "w")
  on.exit(close(f))
  writeLines("x\ty", f)
  for (m in list_of_xy) writeLines(c(sprintf("%.3f\t%.3f", m[, 1], m[, 2]), ""), f)
}

# ---- class: ranked values (lollipop / bar), biggest value on top
tikz_ranked <- function(d, label, value, name) {
  d <- d[order(d[[value]]), ]
  lab <- as.character(d[[label]])
  lab <- ifelse(nchar(lab) > 55, paste0(substr(lab, 1, 52), "..."), lab)
  tikz_write(data.frame(pos = seq_len(nrow(d)), value = d[[value]],
                        label = tex_escape(lab)), name)
}

# ---- class: cumulative time series, one column per series
tikz_series <- function(d, name) {
  s <- names(d)[-1]
  names(d) <- c("year", paste0("s", seq_along(s)))
  tikz_write(d, name)
  tikz_meta(paste0(name, "_meta"), BFseries = paste(sprintf("\\bfitem{%d}{%s}",
            seq_along(s), tex_escape(tools::toTitleCase(tolower(s)))), collapse = ""))
}

# ---- class: choropleth (binned, simplified polygons)
simplify_line <- function(m, tol) {              # Douglas-Peucker
  if (nrow(m) < 3) return(m)
  a <- m[1, ]; b <- m[nrow(m), ]; v <- b - a; len <- sqrt(sum(v^2))
  d <- if (len == 0) sqrt((m[, 1] - a[1])^2 + (m[, 2] - a[2])^2) else
       abs(v[1] * (m[, 2] - a[2]) - v[2] * (m[, 1] - a[1])) / len
  k <- which.max(d)
  if (d[k] <= tol) return(m[c(1, nrow(m)), ])
  rbind(simplify_line(m[1:k, ], tol), simplify_line(m[k:nrow(m), ], tol)[-1, ])
}

tikz_choropleth <- function(map_joined, name, tol = 0.6, min_area = 3) {
  br <- c(0, 5, 10, 25, 50, 100, Inf)
  map_joined <- map_joined[map_joined$region != "Antarctica", ]
  parts <- split(map_joined, map_joined$group)
  bins <- vapply(parts, function(p) {
    v <- p$Documents[1]; if (is.na(v)) 0L else as.integer(cut(v, br)) }, 0L)
  keep <- vapply(seq_along(parts), function(i) {
    p <- parts[[i]]
    diff(range(p$long)) * diff(range(p$lat)) >= min_area || bins[i] > 0 }, TRUE)
  polys <- lapply(parts, function(p) simplify_line(cbind(p$long, p$lat), tol))
  for (b in 0:6) tikz_paths(polys[keep & bins == b], paste0(name, "_bin", b))
  top <- max(map_joined$Documents, na.rm = TRUE)
  tikz_meta(paste0(name, "_meta"),
            BFbins = paste(sprintf("\\bfitem{%d}{%s}", 1:6, c("1--5", "6--10", "11--25", "26--50",
                             "51--100", sprintf("101--%d", max(top, 101)))), collapse = ""))
}

# ---- class: network
tikz_network <- function(net, name, w = 15, h = 11) {
  g <- net$graph
  V <- igraph::as_data_frame(g, "vertices")
  xy <- net$layout[, 1:2]
  x <- rescale_cm(xy[, 1], w, 0.9); y <- rescale_cm(xy[, 2], h, 0.6)
  comm <- match(V$community, sort(unique(V$community)))
  rad <- round(0.07 + 0.22 * sqrt(V$deg / max(V$deg)), 3)
  label <- tex_escape(sub("-[0-9]+$", "", V$name))
  lp <- place_labels(x, y, label, w, h, r = rad, priority = rank(-V$deg, ties.method = "first"),
                     char_w = 0.115, line_h = 0.27, force = TRUE)
  tikz_write(data.frame(x, y, r = rad, cluster = comm), paste0(name, "_nodes"))
  tikz_write(data.frame(x, y, lp, label)[lp$show, c("x", "y", "lx", "ly", "label")],
             paste0(name, "_labels"))
  E <- igraph::as_data_frame(g, "edges")
  i <- match(E$from, V$name); j <- match(E$to, V$name)
  cl <- ifelse(comm[i] == comm[j], comm[i], 0L)   # 0 = between clusters
  for (k in 0:max(comm))
    tikz_paths(lapply(which(cl == k), function(e)
      rbind(c(x[i[e]], y[i[e]]), c(x[j[e]], y[j[e]]))), paste0(name, "_edges", k))
  tikz_meta(paste0(name, "_meta"), BFnclusters = max(comm), BFwidth = w, BFheight = h)
}

# ---- class: strategic diagram (thematic map)
tikz_thematic <- function(cl, name, w = 14, h = 10.5) {
  n <- nrow(cl)
  rx <- cl$rcentrality; ry <- cl$rdensity
  lim <- c(-0.1, n + 1.1)
  cmx <- function(v, s) (v - lim[1]) / diff(lim) * s
  rad <- round(0.25 + 0.75 * sqrt(cl$freq / max(cl$freq)), 3)
  label <- vapply(strsplit(cl$name_full, "\n"), function(s)
    paste(tex_escape(head(s, 2)), collapse = "|"), "")
  lp <- place_labels(cmx(rx, w), cmx(ry, h), label, w, h, r = rad * 0.6,
                     priority = rank(-cl$freq, ties.method = "first"), char_w = 0.13,
                     line_h = 0.34, force = TRUE)
  tikz_write(data.frame(x = round(cmx(rx, w), 3), y = round(cmx(ry, h), 3), r = rad,
                        cluster = seq_len(n), lx = lp$lx, ly = lp$ly,
                        label = gsub("|", "\\\\", label, fixed = TRUE)), name)
  tikz_meta(paste0(name, "_meta"), BFwidth = w, BFheight = h, BFnthemes = n,
            BFxorigin = round(cmx(mean(rx), w), 3), BFyorigin = round(cmx(mean(ry), h), 3))
}

# ---- class: factorial map with cluster hulls (MCA)
tikz_factorial <- function(CS, name, w = 15, h = 11.5) {
  d <- CS$graph_terms$data
  d <- d[!is.na(d$label) & !duplicated(d$label), ]
  x <- rescale_cm(d$Dim1, w, 0.6); y <- rescale_cm(d$Dim2, h, 0.4)
  cl <- as.integer(d$clust)
  # label priority: far from the origin first (most distinctive terms)
  pr <- rank(-(scale(d$Dim1)^2 + scale(d$Dim2)^2), ties.method = "first")
  label <- tex_escape(d$label)
  lp <- place_labels(x, y, label, w, h, r = rep(0.07, length(x)), priority = pr,
                     char_w = 0.12, line_h = 0.28)
  tikz_write(data.frame(x, y, cluster = cl), paste0(name, "_points"))
  tikz_write(data.frame(x, y, lx = lp$lx, ly = lp$ly, cluster = cl, label)[lp$show, ],
             paste0(name, "_labels"))
  for (k in sort(unique(cl))) {
    i <- which(cl == k); i <- i[chull(x[i], y[i])]
    tikz_paths(list(cbind(x, y)[c(i, i[1]), ]), paste0(name, "_hull", k))
  }
  zero <- function(v, cm, s, pad) pad + (0 - min(v)) / diff(range(v)) * (s - 2 * pad)
  lab <- CS$graph_terms$labels
  tikz_meta(paste0(name, "_meta"), BFwidth = w, BFheight = h, BFnclusters = max(cl),
            BFxzero = round(zero(d$Dim1, x, w, 0.6), 3), BFyzero = round(zero(d$Dim2, y, h, 0.4), 3),
            BFxlabel = tex_escape(lab$x), BFylabel = tex_escape(lab$y))
}

# ---- class: dot-and-range (trend topics): median year with interquartile range
tikz_dotrange <- function(d, name) {
  d <- d[order(d$year_med, d$freq), ]
  tikz_write(data.frame(pos = seq_len(nrow(d)), q1 = d$year_q1, med = d$year_med,
                        q3 = d$year_q3, freq = d$freq,
                        minus = d$year_med - d$year_q1, plus = d$year_q3 - d$year_med,
                        label = tex_escape(tolower(as.character(d$item)))), name)
}
