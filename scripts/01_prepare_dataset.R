library(jsonlite)
library(dplyr)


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
raw_dir  <- file.path(repo_dir, "data", "raw")
proc_dir <- file.path(repo_dir, "data", "processed")

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(proc_dir, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------- helpers
get_col <- function(df, candidates) {
  for (col in candidates) {
    if (col %in% names(df)) return(as.character(df[[col]]))
  }
  rep("", nrow(df))
}

na_to_empty <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x
}

clean_doi <- function(doi) {
  s <- tolower(trimws(na_to_empty(doi)))
  s <- sub("^(https?://)?(dx\\.)?doi\\.org/", "", s, perl = TRUE)
  ifelse(nzchar(s), s, NA_character_)
}

clean_title <- function(title) {
  s <- tolower(trimws(na_to_empty(title)))
  s <- gsub("[^[:alnum:][:space:]_]", "", s, perl = TRUE)
  s <- gsub("\\s+", " ", s, perl = TRUE)
  s <- trimws(s)
  ifelse(nzchar(s), s, NA_character_)
}

# Python difflib.SequenceMatcher(None, a, b).ratio() equivalent
seq_matcher_ratio <- function(a, b) {
  if (is.na(a) || is.na(b) || !nzchar(a) || !nzchar(b)) return(0.0)
  if (identical(a, b)) return(1.0)
  ca <- strsplit(a, "", fixed = TRUE)[[1]]
  cb <- strsplit(b, "", fixed = TRUE)[[1]]
  total_len <- length(ca) + length(cb)
  if (total_len == 0L) return(0.0)
  
  lcs_block_sum <- function(i1, i2, j1, j2) {
    if (i1 >= i2 || j1 >= j2) return(0L)
    m <- i2 - i1
    n <- j2 - j1
    dp <- matrix(0L, nrow = m + 1L, ncol = n + 1L)
    best_len <- 0L
    best_i <- i1
    best_j <- j1
    
    for (r in seq_len(m)) {
      ar <- ca[i1 + r - 1L]
      for (c in seq_len(n)) {
        if (identical(ar, cb[j1 + c - 1L])) {
          val <- dp[r, c] + 1L
          dp[r + 1L, c + 1L] <- val
          if (val > best_len) {
            best_len <- val
            best_i <- i1 + r - val
            best_j <- j1 + c - val
          }
        }
      }
    }
    
    if (best_len == 0L) return(0L)
    best_len +
      lcs_block_sum(i1, best_i, j1, best_j) +
      lcs_block_sum(best_i + best_len, i2, best_j + best_len, j2)
  }
  
  (2.0 * lcs_block_sum(1L, length(ca) + 1L, 1L, length(cb) + 1L)) / total_len
}

# --------------------------------------------------- 1. merge Q1 & Q2 files
scopus_q1 <- read.csv(file.path(raw_dir, "Scopus_Q1.csv"), stringsAsFactors = FALSE, encoding = "UTF-8", check.names = FALSE)
scopus_q2 <- read.csv(file.path(raw_dir, "Scopus_Q2.csv"), stringsAsFactors = FALSE, encoding = "UTF-8", check.names = FALSE)
scopus_merged <- bind_rows(
  mutate(scopus_q1, across(everything(), as.character)),
  mutate(scopus_q2, across(everything(), as.character))
)
write.csv(scopus_merged, file.path(raw_dir, "Scopus_merged.csv"), row.names = FALSE, fileEncoding = "UTF-8")

wos_q1 <- read.delim(file.path(raw_dir, "WoS_Q1.txt"), sep = "\t", stringsAsFactors = FALSE, encoding = "UTF-8", quote = "", fill = TRUE, check.names = FALSE)
wos_q2 <- read.delim(file.path(raw_dir, "WoS_Q2.txt"), sep = "\t", stringsAsFactors = FALSE, encoding = "UTF-8", quote = "", fill = TRUE, check.names = FALSE)
wos_merged <- bind_rows(
  mutate(wos_q1, across(everything(), as.character)),
  mutate(wos_q2, across(everything(), as.character))
)
write.table(wos_merged, file.path(raw_dir, "WoS_merged.txt"), sep = "\t", row.names = FALSE, quote = FALSE, fileEncoding = "UTF-8")

extract_oa_items <- function(path) {
  obj <- fromJSON(path, simplifyVector = FALSE)
  if (!is.null(obj$records) && is.list(obj$records)) {
    lapply(obj$records, function(r) list(records = r))
  } else if (is.list(obj)) {
    obj
  } else {
    list()
  }
}

oa_merged_items <- c(
  extract_oa_items(file.path(raw_dir, "OpenAlex_Q1.json")),
  extract_oa_items(file.path(raw_dir, "OpenAlex_Q2.json"))
)
write_json(oa_merged_items, file.path(raw_dir, "OpenAlex_merged.json"), auto_unbox = TRUE, pretty = TRUE)

# --------------------------------------------------- 2. harmonize schemas
issn_wos <- trimws(gsub("(;\\s*)+$", "", gsub("^(;\\s*)+", "", paste(
  trimws(na_to_empty(get_col(wos_merged, c("SN")))),
  trimws(na_to_empty(get_col(wos_merged, c("EI")))),
  sep = "; "
))))

df_wos <- data.frame(
  Source_Database = rep("Web of Science", nrow(wos_merged)),
  Title = na_to_empty(get_col(wos_merged, c("TI"))),
  Authors = na_to_empty(get_col(wos_merged, c("AU"))),
  Year = na_to_empty(get_col(wos_merged, c("PY"))),
  DOI = na_to_empty(get_col(wos_merged, c("DI"))),
  Cited_by_Count = na_to_empty(get_col(wos_merged, c("TC"))),
  Document_Type = na_to_empty(get_col(wos_merged, c("DT"))),
  Record_ID = na_to_empty(get_col(wos_merged, c("UT"))),
  Author_Full_Names = na_to_empty(get_col(wos_merged, c("AF"))),
  Source_Title = na_to_empty(get_col(wos_merged, c("SO"))),
  Publisher = na_to_empty(get_col(wos_merged, c("PU"))),
  ISSN = issn_wos,
  Keywords = na_to_empty(get_col(wos_merged, c("DE"))),
  Keywords_Plus = na_to_empty(get_col(wos_merged, c("ID"))),
  Affiliations = na_to_empty(get_col(wos_merged, c("C1"))),
  Corresponding_Author = na_to_empty(get_col(wos_merged, c("RP"))),
  Open_Access = na_to_empty(get_col(wos_merged, c("OA"))),
  Abstract = na_to_empty(get_col(wos_merged, c("AB"))),
  Cited_References = na_to_empty(get_col(wos_merged, c("CR"))),
  Language = na_to_empty(get_col(wos_merged, c("LA"))),
  Subject_Categories = na_to_empty(get_col(wos_merged, c("WC"))),
  stringsAsFactors = FALSE
)

df_scopus <- data.frame(
  Source_Database = rep("Scopus", nrow(scopus_merged)),
  Title = na_to_empty(get_col(scopus_merged, c("Title"))),
  Authors = na_to_empty(get_col(scopus_merged, c("Authors"))),
  Year = na_to_empty(get_col(scopus_merged, c("Year"))),
  DOI = na_to_empty(get_col(scopus_merged, c("DOI"))),
  Cited_by_Count = na_to_empty(get_col(scopus_merged, c("Cited by"))),
  Document_Type = na_to_empty(get_col(scopus_merged, c("Document Type"))),
  Record_ID = na_to_empty(get_col(scopus_merged, c("EID"))),
  Author_Full_Names = na_to_empty(get_col(scopus_merged, c("Author full names"))),
  Source_Title = na_to_empty(get_col(scopus_merged, c("Source title"))),
  Publisher = na_to_empty(get_col(scopus_merged, c("Publisher"))),
  ISSN = na_to_empty(get_col(scopus_merged, c("ISSN"))),
  Keywords = na_to_empty(get_col(scopus_merged, c("Author Keywords"))),
  Keywords_Plus = na_to_empty(get_col(scopus_merged, c("Index Keywords"))),
  Affiliations = na_to_empty(get_col(scopus_merged, c("Affiliations"))),
  Corresponding_Author = na_to_empty(get_col(scopus_merged, c("Correspondence Address"))),
  Open_Access = na_to_empty(get_col(scopus_merged, c("Open Access"))),
  Abstract = na_to_empty(get_col(scopus_merged, c("Abstract"))),
  Cited_References = na_to_empty(get_col(scopus_merged, c("References"))),
  Language = na_to_empty(get_col(scopus_merged, c("Language of Original Document"))),
  Subject_Categories = na_to_empty(get_col(scopus_merged, c("Subject Area", "Scopus Subject Areas"))),
  stringsAsFactors = FALSE
)

oa_rows <- lapply(oa_merged_items, function(item) {
  rec <- if (is.list(item$records)) item$records else item
  authorships <- if (is.list(rec$authorships)) rec$authorships else list()
  
  authors <- vapply(authorships, function(a) {
    if (is.list(a) && is.list(a$author) && !is.null(a$author$display_name)) {
      as.character(a$author$display_name)
    } else ""
  }, character(1))
  authors <- authors[nzchar(authors)]
  
  loc <- if (is.list(rec$primary_location)) rec$primary_location else list()
  src <- if (is.list(loc$source)) loc$source else list()
  
  affs <- character(0)
  for (a in authorships) {
    if (is.list(a) && is.list(a$raw_affiliation_strings)) {
      for (s in a$raw_affiliation_strings) {
        s_chr <- as.character(s)
        if (nzchar(s_chr) && !(s_chr %in% affs)) affs <- c(affs, s_chr)
      }
    }
  }
  
  corr <- vapply(authorships, function(a) {
    if (is.list(a) && isTRUE(a$is_corresponding) && is.list(a$author) && !is.null(a$author$display_name)) {
      as.character(a$author$display_name)
    } else ""
  }, character(1))
  corr <- corr[nzchar(corr)]
  
  kws <- if (is.list(rec$keywords)) {
    vapply(rec$keywords, function(k) {
      if (is.list(k) && !is.null(k$display_name)) as.character(k$display_name) else ""
    }, character(1))
  } else character(0)
  kws <- kws[nzchar(kws)]
  
  issns <- if (is.list(src$issn)) {
    vapply(src$issn, function(x) if (!is.null(x)) as.character(x) else "", character(1))
  } else character(0)
  issns <- issns[nzchar(issns)]
  
  data.frame(
    Source_Database = "OpenAlex",
    Title = if (!is.null(rec$title)) as.character(rec$title) else "",
    Authors = paste(authors, collapse = "; "),
    Year = if (!is.null(rec$publication_year)) as.character(rec$publication_year) else "",
    DOI = if (!is.null(rec$doi)) as.character(rec$doi) else "",
    Cited_by_Count = if (!is.null(rec$cited_by_count)) as.character(rec$cited_by_count) else "",
    Document_Type = if (!is.null(rec$type)) as.character(rec$type) else "",
    Record_ID = if (!is.null(rec$id)) as.character(rec$id) else "",
    Author_Full_Names = paste(authors, collapse = "; "),
    Source_Title = if (!is.null(src$display_name)) as.character(src$display_name) else "",
    Publisher = if (!is.null(src$host_organization_name)) as.character(src$host_organization_name) else "",
    ISSN = paste(issns, collapse = "; "),
    Keywords = paste(kws, collapse = "; "),
    Keywords_Plus = "",
    Affiliations = paste(affs, collapse = "; "),
    Corresponding_Author = paste(corr, collapse = "; "),
    Open_Access = if (!is.null(loc$is_oa)) as.character(loc$is_oa) else "",
    Abstract = "",
    Cited_References = "",
    Language = if (!is.null(rec$language)) as.character(rec$language) else "",
    Subject_Categories = "",
    stringsAsFactors = FALSE
  )
})
df_oa <- bind_rows(oa_rows)

merged_raw_df <- bind_rows(df_wos, df_scopus, df_oa)
merged_raw_df[is.na(merged_raw_df)] <- ""
raw_out_csv <- file.path(raw_dir, "dataset_raw.csv")
write.csv(merged_raw_df, raw_out_csv, row.names = FALSE, fileEncoding = "UTF-8")

message("Web of Science items: ", nrow(df_wos))
message("Scopus items: ", nrow(df_scopus))
message("OpenAlex items: ", nrow(df_oa))
message("Total merged items: ", nrow(merged_raw_df))

# --------------------------------------------------- 3. deduplicate records
deduplicate_records <- function(input_csv = raw_out_csv,
                                output_csv = file.path(proc_dir, "dataset_final.csv"),
                                jaccard_threshold = 0.85,
                                seq_threshold = 0.90) {
  df <- read.csv(input_csv, stringsAsFactors = FALSE, encoding = "UTF-8", na.strings = character(0))
  original_count <- nrow(df)
  
  prio_map <- c("Web of Science" = 0L, "Scopus" = 1L, "OpenAlex" = 2L)
  prio <- ifelse(df$Source_Database %in% names(prio_map), prio_map[df$Source_Database], 99L)
  year_num <- suppressWarnings(as.numeric(df$Year))
  year_num[is.na(year_num)] <- 9999
  
  c_doi <- clean_doi(df$DOI)
  c_title <- clean_title(df$Title)
  tokens_list <- lapply(c_title, function(t) {
    if (is.na(t) || !nzchar(t)) character(0)
    else unique(Filter(function(w) nchar(w) > 2L, strsplit(t, "\\s+", perl = TRUE)[[1]]))
  })
  
  ord <- order(prio, year_num, seq_len(nrow(df)), method = "radix")
  df_s <- df[ord, , drop = FALSE]
  c_doi_s <- c_doi[ord]
  c_title_s <- c_title[ord]
  tokens_s <- tokens_list[ord]
  rownames(df_s) <- NULL
  
  # Stage 1: Exact normalized DOI deduplication
  seen_dois <- character(0)
  keep_stage1 <- logical(nrow(df_s))
  for (i in seq_len(nrow(df_s))) {
    d <- c_doi_s[i]
    if (!is.na(d)) {
      if (d %in% seen_dois) {
        keep_stage1[i] <- FALSE
      } else {
        seen_dois <- c(seen_dois, d)
        keep_stage1[i] <- TRUE
      }
    } else {
      keep_stage1[i] <- TRUE
    }
  }
  
  df_1 <- df_s[keep_stage1, , drop = FALSE]
  t_1 <- c_title_s[keep_stage1]
  tok_1 <- tokens_s[keep_stage1]
  
  # Stage 2: Exact normalized title + high-similarity near-duplicate check
  kept_indices <- integer(0)
  kept_titles <- character(0)
  kept_tokens <- list()
  
  for (i in seq_len(nrow(df_1))) {
    t <- t_1[i]
    toks <- tok_1[[i]]
    is_dup <- FALSE
    
    if (!is.na(t) && nzchar(t) && length(kept_titles) > 0L) {
      for (k in seq_along(kept_titles)) {
        kt <- kept_titles[k]
        if (is.na(kt) || !nzchar(kt)) next
        if (identical(t, kt)) {
          is_dup <- TRUE
          break
        }
        ktoks <- kept_tokens[[k]]
        if (nchar(t) >= 25L && nchar(kt) >= 25L &&
            abs(nchar(t) - nchar(kt)) <= 20L &&
            length(toks) > 0L && length(ktoks) > 0L) {
          u_len <- length(union(toks, ktoks))
          jaccard <- if (u_len > 0L) length(intersect(toks, ktoks)) / u_len else 0.0
          if (jaccard >= jaccard_threshold) {
            if (seq_matcher_ratio(t, kt) >= seq_threshold) {
              is_dup <- TRUE
              break
            }
          }
        }
      }
    }
    
    if (!is_dup) {
      kept_indices <- c(kept_indices, i)
      kept_titles <- c(kept_titles, ifelse(is.na(t), "", t))
      kept_tokens[[length(kept_tokens) + 1L]] <- toks
    }
  }
  
  df_dedup <- df_1[kept_indices, , drop = FALSE]
  rownames(df_dedup) <- NULL
  
  message("Original record count: ", original_count)
  message("Unique record count: ", nrow(df_dedup))
  message("Number of duplicate records deleted: ", original_count - nrow(df_dedup))
  print(table(df_dedup$Source_Database))
  
  write.csv(df_dedup, output_csv, row.names = FALSE, fileEncoding = "UTF-8")
  message("Saved deduplicated data to '", output_csv, "'")
  invisible(df_dedup)
}

deduplicate_records()
