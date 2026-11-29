# Run metacheck's modules that read only a paper's text on the BES corpus, read from the PDFs
# (data/bes.rds) and from Wiley's XML (data/bes_xml.rds), to compare with the run of October 2026
# in the earlier repository: bes-validation-manuscript, code/01_run_metacheck/03_run_extra_modules.R,
# whose results are the files res_<module>.RData there (1857 papers, 3 October 2026). The modules
# are the same eight: stat_p_exact, stat_p_nonsig, stat_effect_size, coi_check, ethics_check,
# funding_check, prereg_check and power. Each runs on its own, not in a chain, as in October.
#
# power asks a language model about each sentence on statistical power. In October this was
# Groq (llm_model("groq")); here it is gpt-oss:20b-capped in Ollama on the SURF GPU workspace
# metacheckgpu, through the functions of surf_gpu.R (repository bus_factor; the user's .Rprofile
# loads them). The workspace is started only for power, after the other modules, and paused at
# the end, also after an error. The other seven modules run without a language model.
#
# Usage (from the repository root):
#   Rscript code/run_text_modules.R
# Optional: --version LABEL, the end of the result files' names (default: metacheck's version);
# --no-power leaves power out.
#
# FILES: data/text_modules_pdf_<LABEL>.rds and data/text_modules_xml_<LABEL>.rds, each a list
# with run_info and one element per module: the module's output without the papers. A module
# is saved as soon as it is done; run the same command again after an interruption and it
# continues with the modules not yet saved.

args <- commandArgs(TRUE)
arg_value <- function(flag, default) {
  i <- match(flag, args)
  if (is.na(i)) default else args[i + 1]
}
suppressMessages(library(metacheck))
label <- arg_value("--version", as.character(packageVersion("metacheck")))
run_power <- !"--no-power" %in% args

corpora <- c(pdf = "data/bes.rds", xml = "data/bes_xml.rds")
text_modules <- c("stat_p_exact", "stat_p_nonsig", "stat_effect_size", "coi_check",
                  "ethics_check", "funding_check", "prereg_check")

status <- function(...) {
  cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), sprintf(...)))
  utils::flush.console()
}
out_file <- function(corpus) file.path("data", sprintf("text_modules_%s_%s.rds", corpus, label))

# Run one module on one corpus and add it to that corpus's result file.
run_module <- function(corpus, module) {
  res <- if (file.exists(out_file(corpus))) readRDS(out_file(corpus)) else
    list(run_info = list(metacheck_version = as.character(packageVersion("metacheck")),
                         metacheck_sha = utils::packageDescription("metacheck")[["RemoteSha"]],
                         r_version = R.version.string, corpus = corpora[[corpus]],
                         started = format(Sys.time())))
  if (!is.null(res[[module]])) return(invisible())
  papers <- readRDS(corpora[[corpus]])
  status("%s on %d papers from %s.", module, length(papers), corpora[[corpus]])
  t0 <- Sys.time()
  mo <- module_run(papers, module)
  mo <- unclass(mo)[setdiff(names(mo), c("paper", "prev_outputs"))]
  mo$seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (module == "power") {
    mo$llm <- list(model = llm_model(), base_url = Sys.getenv("OLLAMA_BASE_URL"))
  }
  res[[module]] <- mo
  saveRDS(res, paste0(out_file(corpus), ".tmp"))
  file.rename(paste0(out_file(corpus), ".tmp"), out_file(corpus))
  status("%s done in %.1f minutes.", module, mo$seconds / 60)
}

llm_use(FALSE)
for (corpus in names(corpora)) {
  for (m in text_modules) run_module(corpus, m)
}

if (run_power) {
  todo <- names(corpora)[vapply(names(corpora), function(corpus)
    !file.exists(out_file(corpus)) || is.null(readRDS(out_file(corpus))$power), logical(1))]
  if (length(todo)) {
    if (!exists("gpu_start")) {
      sys.source("C:/Users/dlakens/OneDrive - TU Eindhoven/git_repos/bus_factor/surf_gpu.R",
                 envir = environment())
    }
    tryCatch({
      gpu_start()
      gpu_connect()
      for (corpus in todo) run_module(corpus, "power")
    }, finally = gpu_stop())
  }
}
status("Done.")
