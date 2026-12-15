library(bibliometrix)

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

#repo_dir <- "D:/University/Research Project/bilbiographic_investigation"
proc_dir <- file.path(repo_dir, "data", "processed")

dir.create(proc_dir, recursive = TRUE, showWarnings = FALSE)

df <- read.csv(file.path(proc_dir, "dataset_final.csv"), stringsAsFactors = FALSE,
               encoding = "UTF-8", na.strings = c("", "NA"))

# Recode 2025 (Early Access / assigned 2025 volume year) to 2024
n_2025 <- sum(!is.na(df$Year) & as.numeric(df$Year) == 2025)
message("Recoding ", n_2025, " records from Year 2025 to 2024")
df$Year[!is.na(df$Year) & as.numeric(df$Year) == 2025] <- 2024

# ---------------------------------------------------------------- helpers
blank_na <- function(x) { x <- trimws(as.character(x)); x[x == ""] <- NA; x }
up       <- function(x) toupper(blank_na(x))

map_list <- function(x, f, collapse = "; ") {
  vapply(blank_na(x), function(s) {
    if (is.na(s)) return(NA_character_)
    p <- trimws(strsplit(s, ";", fixed = TRUE)[[1]])
    p <- p[p != ""]
    if (!length(p)) return(NA_character_)
    paste(unique(f(p)), collapse = collapse)
  }, character(1), USE.NAMES = FALSE)
}

# --------------------------------------------------- 1. author harmonisation
au_initials <- function(p) toupper(gsub("\\s+", " ", trimws(gsub("[.,]", "", p))))
au_fullname <- function(p) vapply(p, function(n) {
  tok <- strsplit(trimws(gsub("\\s+", " ", gsub("\\.", " ", n))), " ")[[1]]
  if (length(tok) < 2) return(toupper(n))
  toupper(paste(tok[length(tok)], paste(substr(tok[-length(tok)], 1, 1), collapse = "")))
}, character(1), USE.NAMES = FALSE)

is_oa <- df$Source_Database == "OpenAlex"
AU <- ifelse(is_oa,
             map_list(df$Authors, au_fullname, ";"),
             map_list(df$Authors, au_initials, ";"))

AF <- up(gsub("\\s*\\(\\d+\\)", "", df$Author_Full_Names))

# --------------------------------------------------- 2. document types
dt <- tolower(trimws(df$Document_Type))
DT <- ifelse(grepl("review", dt), "REVIEW",
             ifelse(grepl("preprint", dt), "PREPRINT",
                    ifelse(grepl("proceedings|conference", dt) & !grepl("^article", dt), "CONFERENCE PAPER",
                           ifelse(grepl("article", dt), "ARTICLE", toupper(dt)))))

# --------------------------------------------------- 3. build M
SO <- up(df$Source_Title)
M <- data.frame(
  AU  = AU,
  AF  = AF,
  TI  = up(df$Title),
  SO  = SO,
  J9  = SO,
  JI  = SO,
  PY  = as.numeric(df$Year),
  TC  = as.numeric(df$Cited_by_Count),
  DT  = DT,
  DE  = map_list(df$Keywords,      toupper),
  ID  = map_list(df$Keywords_Plus, toupper),
  AB  = up(df$Abstract),
  C1  = up(df$Affiliations),
  RP  = up(df$Corresponding_Author),
  CR  = up(df$Cited_References),
  LA  = up(df$Language),
  WC  = up(df$Subject_Categories),
  PU  = up(df$Publisher),
  SN  = up(df$ISSN),
  OA  = up(df$Open_Access),
  DI  = up(sub("^https?://(dx\\.)?doi\\.org/", "", df$DOI, ignore.case = TRUE)),
  UT  = trimws(df$Record_ID),
  SOURCE_DB = toupper(trimws(df$Source_Database)),
  stringsAsFactors = FALSE
)

M$C1[is_oa] <- NA
M$NR <- ifelse(is.na(M$CR), 0L, lengths(strsplit(M$CR, ";", fixed = TRUE)))
M <- M[!is.na(M$AU) & !is.na(M$TI) & !is.na(M$PY), ]

# --------------------------------------------------- 4. finish + save single M
finish <- function(M, db) {
  M$DB <- db
  class(M) <- c("bibliometrixDB", "data.frame")
  M <- tryCatch(metaTagExtraction(M, Field = "SR"),
                error = function(e) { message("SR failed: ", e$message); M })
  if (is.null(rownames(M)) || anyDuplicated(rownames(M)))
    rownames(M) <- make.unique(if (!is.null(M$SR)) M$SR else paste0("REC_", seq_len(nrow(M))))
  M
}

M <- finish(M, "ISI")
save(M, file = file.path(proc_dir, "dataset_final.RData"))

res <- biblioAnalysis(M, sep = ";")
print(summary(res, k = 10, pause = FALSE))
