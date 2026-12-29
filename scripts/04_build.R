# Imports the converted text file with bibliometrix and checks nothing was lost.
suppressPackageStartupMessages(library(bibliometrix))
M <- convert2df("data/curated/savedrecs.txt", dbsource = "wos", format = "plaintext",
                remove.duplicates = FALSE)
ref <- read.delim("data/curated/dataset_refined.tsv", quote = "", colClasses = "character",
                  comment.char = "", encoding = "UTF-8")
stopifnot(nrow(M) == nrow(ref), setequal(M$UT, toupper(ref$Record_ID)) || setequal(M$UT, ref$Record_ID))

# Early-access records dated 2025 count towards 2024
M$PY <- as.numeric(M$PY)
message("Recoding ", sum(M$PY == 2025, na.rm = TRUE), " records from 2025 to 2024")
M$PY[which(M$PY == 2025)] <- 2024
M$TC <- as.numeric(M$TC)

dt <- tolower(M$DT)
M$DT <- ifelse(grepl("review", dt), "REVIEW",
        ifelse(grepl("preprint", dt), "PREPRINT",
        ifelse(grepl("proceedings|conference", dt) & !grepl("^article", dt), "CONFERENCE PAPER",
        ifelse(grepl("article", dt), "ARTICLE", toupper(dt)))))
M <- M[!is.na(M$AU) & nzchar(M$AU) & !is.na(M$TI) & !is.na(M$PY), ]
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
save(M, file = "data/processed/dataset_final.RData")
message("Documents in M: ", nrow(M))
