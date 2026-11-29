# Compare three versions of the results of code/run_metacheck.R, and three runs of the text
# modules, for documentation/version_comparison.qmd. Saves everything that document reads in
# data/version_comparison.rds.
#
# The three versions of the archiving results (repo_check, data_check, code_check, open_practices,
# ODDPub), all on the 1861 BES papers:
#   v1  data/metacheck_results.rds              metacheck 0.4.2.1 (f7949c05), papers read from PDF
#   v2  data/metacheck_results_f3b61d39.rds     metacheck 0.4.4.27 (08c71711) with reruns in
#                                               0.4.4.31 and 0.4.4.34, from PDF
#   v3  data/metacheck_results_xml_0.5.1.3.rds  metacheck 0.5.1.2 (6518b67c) with one paper rerun
#                                               in 0.5.1.3, papers read from Wiley's XML
# Agreement with Cooper et al. is computed with the pipeline's own functions (code/R/), as for
# the manuscript. Each changed answer is classified by what differs between the two versions.
#
# The three runs of the text modules (stat_p_exact, stat_p_nonsig, stat_effect_size, coi_check,
# ethics_check, funding_check, prereg_check, power):
#   October  E:/bes-validation-manuscript/code/01_run_metacheck/res_<module>.RData (1857 papers,
#            3 October 2026, version not recorded; power with Groq)
#   PDF      data/text_modules_pdf_0.5.1.3.rds (code/run_text_modules.R, data/bes.rds)
#   XML      data/text_modules_xml_0.5.1.3.rds (code/run_text_modules.R, data/bes_xml.rds)
#
# NEEDS: the files above, data/bes.rds (to see whether an address is split in the PDF text),
# the Cooper files the pipeline reads, and the pipeline's store in _targets/ (for the verdicts of
# the disagreement review, which build_disagreement_worklist() carries forward).
#
# Usage (from the repository root): Rscript code/compare_versions.R
# Optional: --october DIR, the folder of the October files.

args <- commandArgs(TRUE)
october_dir <- if ("--october" %in% args) args[match("--october", args) + 1] else
  "E:/bes-validation-manuscript/code/01_run_metacheck"
suppressMessages(library(dplyr))
for (f in list.files("code/R", full.names = TRUE)) source(f)

files <- c(v1 = "data/metacheck_results.rds", v2 = "data/metacheck_results_f3b61d39.rds",
           v3 = "data/metacheck_results_xml_0.5.1.3.rds")
cooper_csv <- "data/cooper_coded_data.csv"; sample_csv <- "data/papers_data.csv"
out <- list(made = format(Sys.time()), files = files)

# == The archiving results, per version ======================================
pick <- function(x, cols) if (is.data.frame(x) && nrow(x)) x[, intersect(cols, names(x)), drop = FALSE] else NULL
feat <- list(); runs <- list(); stats <- list(); master <- list()
for (v in names(files)) {
  r <- readRDS(files[[v]])
  rc <- module_results(r, "repo_check"); dc <- module_results(r, "data_check"); cc <- module_results(r, "code_check")
  cvm <- build_cooper_vs_metacheck(recreate_cooper_columns(rc, dc, cc), cooper_csv, sample_csv)
  wl <- build_disagreement_worklist(cvm, "data/review/disagreement_review_data.xlsx", "disagreement_worklist")
  mc <- build_master_comparison(cvm, module_results(r, "open_practices"), module_results(r, "oddpub"), cooper_csv, sample_csv)
  stats[[v]] <- compute_comparison_statistics(mc, wl$review)
  master[[v]] <- mc
  ri <- r$run_info; st <- r$summary_table; tm <- ri$timing
  runs[[v]] <- data.frame(
    version = v, metacheck = ri$metacheck_version, sha = substr(ri$metacheck_sha %||% NA_character_, 1, 8),
    base = if (!is.null(ri$rerun)) sprintf("%s (%s), %d papers rerun", ri$rerun$base$metacheck_version,
      substr(ri$rerun$base$metacheck_sha, 1, 8), length(ri$rerun$paper_ids)) else NA_character_,
    corpus = ri$settings$corpus %||% "data/bes.rds", started = substr(ri$rerun$base$started %||% ri$started, 1, 10),
    papers = ri$n_papers, papers_with_files = sum(st$files_n > 0, na.rm = TRUE),
    repositories = sum(st$repo_n, na.rm = TRUE), files = sum(st$files_n, na.rm = TRUE),
    data_files = sum(st$files_data, na.rm = TRUE), code_files = sum(st$files_code, na.rm = TRUE),
    errors = NROW(r$errors),
    hours_without_repro = sum(tm$seconds[tm$module != "reproducibility_check"], na.rm = TRUE) / 3600)
  repos <- r$repo_check$table |> summarise(n_files = n(), .by = c(paper_id, repo_url))
  feat[[v]] <- list(
    repos = repos,
    data = r$data_check$structure |> filter(data_type == "data") |>
      summarise(n_data = n(), n_dl = sum(!is.na(file_location) & nzchar(file_location)),
                n_usable = sum(tabular_usable %in% TRUE & !is.na(file_location) & nzchar(file_location)),
                .by = c(paper_id, repo_url)),
    data_files = pick(r$data_check$structure, c("paper_id", "repo_url", "file_name", "data_type", "file_location")),
    code = r$code_check$table |> summarise(n_code = n(), .by = c(paper_id, repo_url)),
    readme = pick(r$repo_check$table[r$repo_check$table$doc_role %in% "readme", ], c("paper_id", "repo_url")),
    gated = pick(r$repo_check$gated_repos, c("paper_id", "repo_url", "repo_error")),
    ownership = pick(r$repo_check$ownership, c("paper_id", "repo_url", "source", "ownership", "ownership_reason", "context")),
    not_checked = pick(r$repo_check$table_not_checked, c("paper_id", "repo_url")),
    supplement = pick(r$repo_check$supplement_files, c("paper_id", "repo_url", "file_name", "copy_of")),
    partial = pick(r$data_check$previews_partial, c("paper_id", "source_file", "n_rows", "kept_rows")))
  rm(r, rc, dc, cc); gc()
}
out$runs <- bind_rows(runs)

# Agreement per question and version
bool_q <- c("data_availability", "data_license", "data_download", "code_archived", "code_download", "any_readme")
out$agreement <- bind_rows(lapply(names(stats), function(v) bind_rows(lapply(bool_q, function(q) {
  x <- stats[[v]]$results[[q]]
  data.frame(version = v, question = q, label = x$label, n = x$n_both_coded, tp = x$tp, fn = x$fn, fp = x$fp, tn = x$tn,
             accuracy = x$accuracy, sensitivity = x$sensitivity, specificity = x$specificity)
}))))
out$platform_agreement <- bind_rows(lapply(names(stats), function(v) bind_rows(lapply(c("data_archive", "code_archive"), function(q) {
  x <- stats[[v]]$results[[q]]
  data.frame(version = v, question = q, n = x$n_both_coded, pct_agree = x$pct_agree, pct_any_overlap = x$pct_any_overlap)
}))))
out$verdicts <- bind_rows(lapply(names(stats), function(v) bind_rows(lapply(names(stats[[v]]$verdict_tallies), function(q) {
  t <- stats[[v]]$verdict_tallies[[q]]
  if (!length(t)) return(NULL)
  data.frame(version = v, question = q, verdict = names(t), n = as.integer(t))
}))))
# open_practices and ODDPub against Cooper's own data_open and code_open columns, as
# build_master_comparison() computes it
out$open_practices <- bind_rows(lapply(names(master), function(v) {
  a <- attr(master[[v]], "accuracy_summary")
  bind_rows(lapply(names(a), function(nm) data.frame(
    version = v, what = sub("^.*_", "", nm), module = ifelse(grepl("^oddpub", nm), "oddpub", "open_practices"),
    n = a[[nm]]$n, accuracy = a[[nm]]$accuracy, sensitivity = a[[nm]]$sensitivity, specificity = a[[nm]]$specificity)))
}))

# == Each changed answer and what differs between the versions ==============
cbool <- function(x, pos, neg) { o <- rep(NA, length(x)); o[x %in% pos] <- TRUE; o[x %in% neg] <- FALSE; o }
qspec <- list(data_availability = list("data_availability", "mc_data_availability", "Yes", c("No", "No, but they are available on request"), "files"),
              data_license = list("data_license", "mc_data_license", "Yes", "No", "data"),
              data_download = list("data_download", "mc_data_download", c("Yes", "Yes, but not all data"), "No", "data"),
              code_archived = list("code_archived", "mc_code_archived", "Yes", "No", "code"),
              code_download = list("code_download", "mc_code_download", "Yes", "No", "code"),
              any_readme = list("cooper_any_readme", "mc_any_readme", TRUE, FALSE, "readme"))
stopifnot(identical(master$v1$article_id, master$v2$article_id), identical(master$v1$article_id, master$v3$article_id))

# One form of a repository address: its DOI when it holds one, else the address without
# scheme, www and final slash.
norm <- function(u) {
  u <- tolower(trimws(u))
  is_doi <- grepl("10[.][0-9]{4,9}/", u)
  o <- sub("/+$", "", sub("^(https?://)?(www[.])?", "", u))
  o[is_doi] <- sub("[.]$", "", regmatches(u, regexpr("10[.][0-9]{4,9}/[^ ?#]+", u)))
  sub("/+$", "", o)
}
platform <- function(n) case_when(
  grepl("dryad", n) ~ "Dryad", grepl("zenodo", n) ~ "Zenodo", grepl("figshare|^10[.]6084", n) ~ "Figshare",
  grepl("github", n) ~ "GitHub", grepl("osf[.]io|^10[.]17605", n) ~ "OSF", grepl("^10[.]18739|knb|dataone", n) ~ "DataONE",
  grepl("dataverse|^10[.]7910|^10[.]34894|^10[.]7939|^10[.]17026|dans", n) ~ "Dataverse or DANS", TRUE ~ "other")
repo_set <- function(f, id, what) {
  u <- switch(what, files = f$repos$repo_url[f$repos$paper_id == id], data = f$data$repo_url[f$data$paper_id == id],
              code = f$code$repo_url[f$code$paper_id == id], readme = f$readme$repo_url[f$readme$paper_id == id])
  unique(norm(u[!is.na(u)]))
}
# Why a repository one version has is missing in the other version f
why_absent <- function(f, id, n) {
  ow <- f$ownership
  if (!is.null(ow)) {
    o <- ow[ow$paper_id == id & norm(ow$repo_url) == n, ]
    if (nrow(o) && !any(o$ownership %in% c("own_this", "own"))) return(paste0("set aside as ", paste(unique(o$ownership), collapse = "/")))
  }
  if (!is.null(f$not_checked) && any(f$not_checked$paper_id == id & norm(f$not_checked$repo_url) == n)) return("set aside, not checked")
  if (!is.null(f$gated)) { g <- f$gated[f$gated$paper_id == id & norm(f$gated$repo_url) == n, ]; if (nrow(g)) return("found, not listed") }
  if (!is.null(ow) && any(ow$paper_id == id & norm(ow$repo_url) == n)) return("found, no files")
  "not found"
}
pdf_text <- vapply(readRDS("data/bes.rds"), function(p) tolower(paste(p$text$text, collapse = " ")), "")
in_pdf <- function(id, n) {
  t <- pdf_text[[id]]; if (is.null(t)) return(NA_character_)
  if (grepl(n, t, fixed = TRUE)) "whole in the PDF text" else
    if (grepl(gsub(" ", "", n), gsub(" ", "", t), fixed = TRUE)) "split in the PDF text" else "not in the PDF text"
}
classify <- function(q, a, b) {
  p <- qspec[[q]]; m1 <- master$v1
  coop <- if (q == "any_readme") m1$cooper_any_readme else cbool(m1[[p[[1]]]], p[[3]], p[[4]])
  x <- master[[a]][[p[[2]]]]; y <- master[[b]][[p[[2]]]]
  ch <- which(!(is.na(x) & is.na(y)) & (is.na(x) != is.na(y) | (!is.na(x) & !is.na(y) & x != y)))
  bind_rows(lapply(ch, function(i) {
    id <- m1$article_id[i]; fa <- feat[[a]]; fb <- feat[[b]]
    sa <- repo_set(fa, id, p[[5]]); sb <- repo_set(fb, id, p[[5]])
    lost <- setdiff(sa, sb); gained <- setdiff(sb, sa)
    parts <- c(vapply(lost, function(n) sprintf("lost: %s (%s)", platform(n), why_absent(fb, id, n)), ""),
               vapply(gained, function(n) sprintf("gained: %s (%s in %s%s)", platform(n), why_absent(fa, id, n), a,
                                                  if (b == "v3") paste0("; ", in_pdf(id, n)) else ""), ""))
    if (!length(parts)) {
      parts <- if (q %in% c("data_download")) {
        da <- fa$data[fa$data$paper_id == id, ]; db <- fb$data[fb$data$paper_id == id, ]
        sprintf("same repositories; data files downloaded %d of %d in %s, %d of %d in %s",
                sum(da$n_dl), sum(da$n_data), a, sum(db$n_dl), sum(db$n_data), b)
      } else if (q == "data_license") "same repositories, licence read differently" else "same repositories, files classified differently"
    }
    first <- parts[1]
    data.frame(paper_id = id, question = q, pair = paste0(a, ">", b), cooper = coop[i], before = x[i], after = y[i],
               cause = paste(parts, collapse = "; "),
               class = if (length(lost) + length(gained)) sub("^(lost|gained):.*$", "\\1", first) else "same repositories",
               reason = if (grepl("[(]", first)) sub("^[^(]*[(]([^;)]*).*$", "\\1", first) else sub("^same repositories[;,]? ?", "", first))
  }))
}
changes <- bind_rows(lapply(names(qspec), function(q) bind_rows(classify(q, "v1", "v2"), classify(q, "v2", "v3"))))
changes$direction <- with(changes, ifelse(is.na(before), "answer added", ifelse(is.na(after), "answer removed",
  ifelse(is.na(cooper), "Cooper did not code", ifelse(after == cooper, "now agrees with Cooper", "now disagrees with Cooper")))))
changes$reason_group <- sub(" in v[12].*$", "", changes$reason)
changes$reason_group[grepl("^same repositories|^data files|licence read|files classified", changes$cause)] <- "same repositories"
out$changes <- changes

# The download answers that depend on files fetched only for the code run (v2), see the document
dl_added <- changes$paper_id[changes$question == "data_download" & changes$pair == "v1>v2" & changes$reason_group == "same repositories" & changes$direction == "answer added"]
dl_removed <- changes$paper_id[changes$question == "data_download" & changes$pair == "v2>v3" & changes$reason_group == "same repositories" & changes$direction == "answer removed"]
ext_of <- function(v, ids) {
  s <- feat[[v]]$data_files; s <- s[s$paper_id %in% ids & s$data_type %in% "data" & !is.na(s$file_location), ]
  sort(table(tolower(sub("^.*[.]", ".", s$file_name))), decreasing = TRUE)
}
out$download_for_run <- list(added_v1_v2 = dl_added, removed_v2_v3 = dl_removed, both = intersect(dl_added, dl_removed),
                             extensions_v2 = head(ext_of("v2", dl_removed), 12))

# Ownership: deposits set aside although a data statement of the paper names them
ds_pat <- "^(all |the )?(raw |underlying |complete )?(data|datasets?|data and code|data and r code|code and data)( (sets?|files?|used|underlying|supporting|for this (study|paper|article)))?[^.]{0,60}(are|is|have been|were)? ?(available|deposited|archived|accessible|publicly)"
out$ownership <- bind_rows(lapply(c("v2", "v3"), function(v) {
  ow <- feat[[v]]$ownership; ow$ctx <- tolower(trimws(sub(" [|][|] .*$", "", ow$context)))
  ds <- ow[grepl(ds_pat, ow$ctx) & !ow$ownership %in% c("own_this", "own"), ]
  rp <- feat[[v]]$repos
  made <- ow[ow$ownership_reason %in% "the paper says it was made for this study", ]
  made_listed <- paste(made$paper_id, made$repo_url) %in% paste(rp$paper_id, rp$repo_url)
  data.frame(version = v, rows = nrow(ow), own = sum(ow$ownership %in% c("own_this", "own")),
             data_statement_set_aside = nrow(ds), data_statement_papers = length(unique(ds$paper_id)),
             made_for_study_from_references_listed = sum(made_listed & made$source == "reference"))
}))
out$ownership_v3_data_statement <- {
  ow <- feat$v3$ownership; ow$ctx <- tolower(trimws(sub(" [|][|] .*$", "", ow$context)))
  ow[grepl(ds_pat, ow$ctx) & !ow$ownership %in% c("own_this", "own"), c("paper_id", "repo_url", "ownership", "ownership_reason", "context")]
}
out$supplement <- if (!is.null(feat$v3$supplement)) data.frame(
  files = nrow(feat$v3$supplement), papers = length(unique(feat$v3$supplement$paper_id)),
  copies = sum(!is.na(feat$v3$supplement$copy_of))) else NULL
out$partial <- feat$v3$partial

# == The text modules ==========================================================
mods <- c("stat_p_exact", "stat_p_nonsig", "stat_effect_size", "coi_check", "ethics_check", "funding_check", "prereg_check", "power")
pdfm <- readRDS("data/text_modules_pdf_0.5.1.3.rds"); xmlm <- readRDS("data/text_modules_xml_0.5.1.3.rds")
octm <- lapply(setNames(mods, mods), function(m) {
  e <- new.env(); load(file.path(october_dir, sprintf("res_%s.RData", m)), envir = e)
  get(paste0("res_", m), e)[c("table", "summary_table")]
})
ids <- octm$stat_p_exact$summary_table$paper_id
text_runs <- list(October = octm, PDF = pdfm[mods], XML = xmlm[mods])
in_ids <- function(t) if (is.data.frame(t) && "paper_id" %in% names(t)) t[t$paper_id %in% ids, , drop = FALSE] else data.frame(paper_id = character(0))
out$text_info <- list(n_papers = length(ids), pdf = pdfm$run_info, xml = xmlm$run_info,
                      seconds = sapply(mods, function(m) c(PDF = pdfm[[m]]$seconds, XML = xmlm[[m]]$seconds)),
                      power_llm = list(pdf = pdfm$power$llm, xml = xmlm$power$llm))
out$text_counts <- bind_rows(lapply(mods, function(m) bind_rows(lapply(names(text_runs), function(r) {
  t <- in_ids(text_runs[[r]][[m]]$table)
  data.frame(module = m, run = r, rows = nrow(t), papers = length(unique(t$paper_id)))
}))))
summ <- function(r, m, col) { s <- text_runs[[r]][[m]]$summary_table; s[[col]][match(ids, s$paper_id)] }
out$text_summary <- bind_rows(lapply(mods, function(m) {
  cols <- Reduce(intersect, lapply(text_runs, function(x) setdiff(names(x[[m]]$summary_table), "paper_id")))
  bind_rows(lapply(cols, function(col) {
    v <- lapply(names(text_runs), function(r) summ(r, m, col))
    if (!all(vapply(v, function(z) is.numeric(z) || is.logical(z), TRUE))) return(NULL)
    data.frame(module = m, column = col, October = sum(as.numeric(v[[1]]), na.rm = TRUE), PDF = sum(as.numeric(v[[2]]), na.rm = TRUE),
               XML = sum(as.numeric(v[[3]]), na.rm = TRUE), changed_october_pdf = sum(!mapply(identical, v[[1]], v[[2]])),
               changed_pdf_xml = sum(!mapply(identical, v[[2]], v[[3]])))
  }))
}))
out$p_by_section <- bind_rows(lapply(names(text_runs), function(r) {
  t <- in_ids(text_runs[[r]]$stat_p_exact$table)
  as.data.frame(table(section_type = ifelse(is.na(t$section_type), "none", t$section_type)), responseName = "p_values") |> mutate(run = r)
}))
out$p_largest_sentence <- bind_rows(lapply(c("PDF", "XML"), function(r) {
  t <- in_ids(text_runs[[r]]$stat_p_exact$table); k <- table(paste(t$paper_id, t$text_id))
  data.frame(run = r, sentences = length(k), max_in_one_sentence = max(k), in_sentences_with_10_or_more = sum(k[k >= 10]))
}))
out$funding_source <- as.data.frame(table(source = summ("XML", "funding_check", "funding_source"), useNA = "ifany"))
out$coi_source <- as.data.frame(table(source = summ("XML", "coi_check", "coi_source"), useNA = "ifany"))
out$ethics <- list(
  october_pdf = as.data.frame(table(October = summ("October", "ethics_check", "needs_ethics"), PDF = summ("PDF", "ethics_check", "needs_ethics"), useNA = "ifany")),
  pdf_xml = as.data.frame(table(PDF = summ("PDF", "ethics_check", "needs_ethics"), XML = summ("XML", "ethics_check", "needs_ethics"), useNA = "ifany")),
  source_pdf = as.data.frame(table(source = summ("PDF", "ethics_check", "data_source"), useNA = "ifany")),
  source_xml = as.data.frame(table(source = summ("XML", "ethics_check", "data_source"), useNA = "ifany")),
  newly_needed_without_statement = sum(summ("October", "ethics_check", "needs_ethics") %in% FALSE &
    summ("PDF", "ethics_check", "needs_ethics") %in% TRUE & !summ("PDF", "ethics_check", "ethics_approved") %in% TRUE))
es <- in_ids(pdfm$stat_effect_size$table)
out$effect_size <- data.frame(run = "PDF", tests = nrow(es), t_tests = sum(es$test == "t-test"), F_tests = sum(es$test == "F-test"),
                              with_effect_size = sum(!is.na(es$es) & nzchar(es$es)), papers = length(unique(es$paper_id)))
pw <- lapply(text_runs, function(x) in_ids(x$power$table))
out$power <- list(
  papers = sapply(pw, function(t) length(unique(t$paper_id))),
  overlap_october_pdf = length(intersect(unique(pw$October$paper_id), unique(pw$PDF$paper_id))),
  overlap_pdf_xml = length(intersect(unique(pw$PDF$paper_id), unique(pw$XML$paper_id))),
  type = bind_rows(lapply(names(pw), function(r) as.data.frame(table(power_type = pw[[r]]$power_type, useNA = "ifany")) |> mutate(run = r))))

# == The check by hand of the ownership judgements (code/ownership_review.R) ==========
rev <- read.csv("data/review/ownership_review_data.csv", stringsAsFactors = FALSE, na.strings = "")
rev$judged <- ifelse(rev$ownership %in% c("own_this", "own"), "own", "not own")
out$ownership_review <- rev
# For each answer that changed because a repository was set aside (lost) or kept (gained),
# whether the ownership judgements behind it in the later version were right
later <- c("v1>v2" = "v2", "v2>v3" = "v3")
link <- changes[changes$class %in% c("lost", "gained") & grepl("set aside", changes$reason) |
                changes$class == "gained" & changes$pair == "v2>v3", ]
link$version <- later[link$pair]
link$judgements <- mapply(function(id, v, cls) {
  r <- rev[rev$group == "A" & rev$paper_id == id & rev$version == v, ]
  r <- if (cls == "lost") r[r$judged == "not own", ] else r[r$judged == "own", ]
  if (!nrow(r)) return(NA_character_)
  if (any(r$verdict == "wrong")) "a judgement wrong" else if (all(r$verdict %in% c("right", "partly"))) "judgements right" else "unclear"
}, link$paper_id, link$version, link$class)
out$ownership_link <- link
saveRDS(out, "data/version_comparison.rds")
cat("Saved data/version_comparison.rds:", nrow(changes), "changed answers,", nrow(out$text_counts), "text module counts.\n")
