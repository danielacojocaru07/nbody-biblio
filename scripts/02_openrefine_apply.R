# Sends openrefine/operations.json to a RUNNING OpenRefine (default port 3333)
# and saves the curated TSV. Same result by hand: create a project from
# data/processed/dataset_final.csv (leave "Parse cell text into numbers" off),
# Undo/Redo > Apply..., paste operations.json, Export > Tab-separated value.
suppressPackageStartupMessages(library(httr2))
base <- Sys.getenv("OPENREFINE_URL", "http://127.0.0.1:3333")
input <- "data/processed/dataset_final.csv"
output <- "data/curated/dataset_refined.tsv"
dir.create("data/curated", recursive = TRUE, showWarnings = FALSE)

jar <- tempfile()
call_or <- function(path) request(base) |> req_url_path(path) |>
  req_cookie_preserve(jar) |> req_options(noproxy = "127.0.0.1,localhost")
token <- call_or("/command/core/get-csrf-token") |> req_perform() |> resp_body_json() |> getElement("token")

resp <- call_or("/command/core/create-project-from-upload") |>
  req_url_query(csrf_token = token) |>
  req_body_multipart(`project-file` = curl::form_file(input),
                     `project-name` = "nbody-curation",
                     format = "text/line-based/*sv",
                     options = '{"separator":",","encoding":"UTF-8","guessCellValueTypes":false,"processQuotes":true}') |>
  req_options(followlocation = FALSE) |> req_perform()
id <- sub(".*project=", "", resp_header(resp, "location"))
stopifnot(nzchar(id))

res <- call_or("/command/core/apply-operations") |>
  req_url_query(project = id, csrf_token = token) |>
  req_body_form(operations = paste(readLines("scripts/operations.json", encoding = "UTF-8", warn = FALSE), collapse = "\n")) |>
  req_perform() |> resp_body_json(check_type = FALSE)
if (!identical(res$code, "ok")) stop("OpenRefine refused the operations: ", res$message)

call_or("/command/core/export-rows") |>
  req_url_query(project = id, format = "tsv", csrf_token = token) |>
  req_body_form(engine = '{"facets":[],"mode":"row-based"}') |>
  req_perform(path = output)
call_or("/command/core/delete-project") |> req_url_query(project = id, csrf_token = token) |>
  req_method("POST") |> req_perform()
message("Curated data written to ", output)
