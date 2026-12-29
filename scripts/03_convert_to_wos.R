# Converts a curated CSV/TSV (OpenRefine export) to the Web of Science plain-text
# format. Accepts the merged 21-column schema, a native Scopus CSV, or a WoS
# tab-delimited export.
#   Rscript scripts/03_convert_to_wos.R [input] [output]

read_table_any <- function(path) {
  first <- readLines(path, n = 1, encoding = "UTF-8", warn = FALSE)
  sep <- if (grepl("\t", first)) "\t" else ","
  d <- read.table(path, header = TRUE, sep = sep, quote = if (sep == ",") "\"" else "", comment.char = "",
                  colClasses = "character", check.names = FALSE, fill = TRUE,
                  fileEncoding = "UTF-8-BOM", na.strings = character(0))
  d[is.na(d)] <- ""
  # OpenRefine's TSV exporter writes a literal backslash as two
  if (sep == "\t") d[] <- lapply(d, function(x) gsub("\\\\", "\\", x, fixed = TRUE))
  d
}

# Map native Scopus or WoS column names onto the merged schema
to_schema <- function(d) {
  if ("Source_Database" %in% names(d)) return(d)
  if ("EID" %in% names(d)) {
    map <- c(Title = "Title", Authors = "Authors", Year = "Year", DOI = "DOI",
             Cited_by_Count = "Cited by", Document_Type = "Document Type", Record_ID = "EID",
             Author_Full_Names = "Author full names", Source_Title = "Source title",
             Publisher = "Publisher", ISSN = "ISSN", Keywords = "Author Keywords",
             Keywords_Plus = "Index Keywords", Affiliations = "Affiliations",
             Corresponding_Author = "Correspondence Address", Open_Access = "Open Access",
             Abstract = "Abstract", Cited_References = "References",
             Language = "Language of Original Document")
    db <- "Scopus"
  } else if ("UT" %in% names(d)) {
    map <- c(Title = "TI", Authors = "AU", Year = "PY", DOI = "DI", Cited_by_Count = "TC",
             Document_Type = "DT", Record_ID = "UT", Author_Full_Names = "AF", Source_Title = "SO",
             Publisher = "PU", ISSN = "SN", Keywords = "DE", Keywords_Plus = "ID",
             Affiliations = "C1", Corresponding_Author = "RP", Open_Access = "OA",
             Abstract = "AB", Cited_References = "CR", Language = "LA", Subject_Categories = "WC")
    db <- "Web of Science"
  } else stop("Unknown input schema: expected Source_Database, EID (Scopus) or UT (WoS)")
  out <- data.frame(Source_Database = rep(db, nrow(d)))
  for (n in names(map)) out[[n]] <- if (map[[n]] %in% names(d)) d[[map[[n]]]] else ""
  if (is.null(out$Subject_Categories)) out$Subject_Categories <- ""
  out
}

clean <- function(x) trimws(gsub("[\r\n\t ]+", " ", x))
pieces <- function(x, pattern = ";") {
  p <- clean(strsplit(x, pattern, perl = TRUE)[[1]])
  p[p != ""]
}

# Scopus reference "A B.; C D., Title, Journal, 33, 10, pp. 1-9, (1997)"
# becomes WoS style  "A B, 1997, JOURNAL, V33, P1"
scopus_ref <- function(r) {
  year <- regmatches(r, regexec("\\(((19|20)[0-9]{2})\\)\\s*$", r))[[1]]
  if (!length(year)) return(gsub(";", ",", r))
  body <- sub("[, ]*\\([0-9]{4}\\)\\s*$", "", r)
  author <- "^\\s*[^;,()]+? (?:\\p{Lu}\\p{Ll}?\\.[ -]?)+(?:Jr\\.)?\\s*[;,]\\s*"
  first <- regmatches(body, regexpr(author, body, perl = TRUE))
  if (!length(first)) return(gsub(";", ",", r))
  rest <- body
  while (grepl(author, rest, perl = TRUE)) rest <- sub(author, "", rest, perl = TRUE)
  parts <- pieces(rest, ",")
  num <- which(grepl("^([0-9]+|pp?\\. .*)$", parts))
  src <- if (length(num) && num[1] > 1) parts[num[1] - 1] else if (length(parts)) parts[length(parts)] else ""
  vol <- if (length(num) && grepl("^[0-9]+$", parts[num[1]])) paste0("V", parts[num[1]]) else ""
  page <- regmatches(rest, regexec("pp?\\. ([0-9]+)", rest))[[1]]
  doi <- regmatches(r, regexpr("10\\.[0-9]{4,9}/[^ ,;]+", r))
  name <- gsub("[.;,]", "", sub("\\s*[;,]\\s*$", "", first))
  paste(c(clean(name), year[2], toupper(src), if (nzchar(vol)) vol,
          if (length(page)) paste0("P", page[2]), if (length(doi)) paste("DOI", doi)),
        collapse = ", ")
}

field <- function(tag, values) {
  values <- clean(values); values <- values[values != ""]
  if (!length(values)) return(character(0))
  c(paste(tag, values[1]), if (length(values) > 1) paste0("   ", values[-1]))
}

record_to_wos <- function(r) {
  db <- r[["Source_Database"]]
  # Scopus separates references with ";" and ALSO authors inside a reference,
  # so split only after the closing "(year)"
  cr <- if (db == "Scopus") {
    vapply(pieces(r[["Cited_References"]], "(?<=\\([0-9]{4}\\));\\s*"), scopus_ref, "")
  } else pieces(r[["Cited_References"]])
  c1 <- if (db == "OpenAlex") character(0)   # raw strings, not parseable
        else if (db == "Web of Science") pieces(r[["Affiliations"]], ";\\s*(?=\\[)")
        else pieces(r[["Affiliations"]])
  dt <- tolower(r[["Document_Type"]])
  pt <- if (grepl("proceedings|conference", dt)) "C" else "J"
  c(paste("PT", pt),
    field("AU", pieces(r[["Authors"]])),
    field("AF", pieces(r[["Author_Full_Names"]])),
    field("TI", r[["Title"]]),
    field("SO", toupper(r[["Source_Title"]])),
    field("LA", r[["Language"]]),
    field("DT", r[["Document_Type"]]),
    field("DE", paste(pieces(r[["Keywords"]]), collapse = "; ")),
    field("ID", paste(pieces(r[["Keywords_Plus"]]), collapse = "; ")),
    field("AB", r[["Abstract"]]),
    field("C1", if (length(c1)) paste0(sub("[.; ]+$", "", c1), ".") else c1),
    field("RP", r[["Corresponding_Author"]]),
    field("CR", cr),
    field("NR", as.character(length(cr))),
    field("TC", r[["Cited_by_Count"]]),
    field("PU", r[["Publisher"]]),
    field("SN", r[["ISSN"]]),
    field("J9", toupper(r[["Source_Title"]])),
    field("JI", toupper(r[["Source_Title"]])),
    field("PY", r[["Year"]]),
    field("DI", sub("^https?://(dx\\.)?doi\\.org/", "", r[["DOI"]], ignore.case = TRUE)),
    field("OA", r[["Open_Access"]]),
    field("WC", r[["Subject_Categories"]]),
    field("UT", r[["Record_ID"]]),
    "ER", "")
}

convert_to_wos_text <- function(input, output) {
  d <- to_schema(read_table_any(input))
  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
  body <- unlist(lapply(seq_len(nrow(d)), function(i) record_to_wos(as.list(d[i, ]))))
  con <- file(output, "w", encoding = "UTF-8"); on.exit(close(con))
  writeLines(c("FN Clarivate Analytics Web of Science", "VR 1.0", body, "EF"), con)
  message(nrow(d), " records written to ", output)
  invisible(nrow(d))
}

args <- commandArgs(trailingOnly = TRUE)
convert_to_wos_text(if (length(args) >= 1) args[1] else "data/curated/dataset_refined.tsv",
                    if (length(args) >= 2) args[2] else "data/curated/savedrecs.txt")
