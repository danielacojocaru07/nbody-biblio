# Full reproduction. Start OpenRefine first, then from the repository root:
#   Rscript run_all.R
if (.Platform$OS.type == "unix") Sys.setenv(LANG = "C.UTF-8", LC_ALL = "C.UTF-8")
rscript <- file.path(R.home("bin"), "Rscript")
for (s in c("01_prepare_dataset.R", "02_openrefine_apply.R", "03_convert_to_wos.R",
            "04_build.R", "05_analysis.R")) {
  message("\n=== ", s, " ===")
  if (system2(rscript, file.path("scripts", s)) != 0) stop(s, " failed")
}
