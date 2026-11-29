# Read Wiley's full-text XML of the 1861 BES papers into one paper list, data/bes_xml.rds,
# for a run of metacheck on the XML instead of the PDFs (code/run_metacheck.R --corpus).
# Each paper has the same id as in data/bes.rds, the papers as GROBID read their PDFs.
#
# NEEDS: metacheck 0.5.1 or later, whose read() reads publisher XML; the XML files from
# the private repository scienceverse/papers_private, release bes-2026-08-29, asset
# bes_xml.zip, unpacked into one folder (one file per paper, <paper id>.xml); and
# data/bes.rds, for the paper ids and DOIs.
#
# Usage (from the repository root):
#   Rscript code/read_xml_corpus.R --xml E:/bes_xml
# Optional: --out FILE (default data/bes_xml.rds); --workers N (default 4).
#
# A file that cannot be read is left out, and its error is written to the --failures file
# (default data/bes_xml_failures.csv), together with papers whose DOI in the XML differs from
# the DOI in data/bes.rds.

args <- commandArgs(TRUE)
arg_value <- function(flag, default) {
  i <- match(flag, args)
  if (is.na(i)) default else args[i + 1]
}
xml_dir <- arg_value("--xml", "E:/bes_xml")
out_file <- arg_value("--out", "data/bes_xml.rds")
fail_file <- arg_value("--failures", "data/bes_xml_failures.csv")
n_workers <- as.integer(arg_value("--workers", 4))

suppressMessages(library(metacheck))
pdf_papers <- readRDS("data/bes.rds")
ids <- names(pdf_papers)
pdf_doi <- vapply(pdf_papers, function(p) p$info$doi[1], "")
rm(pdf_papers)
files <- file.path(xml_dir, paste0(ids, ".xml"))
stopifnot(all(file.exists(files)))

read_one <- function(file) {
  suppressMessages(library(metacheck))
  tryCatch(read(file), error = function(e) conditionMessage(e))
}
cl <- parallel::makeCluster(n_workers)
t0 <- Sys.time()
papers <- parallel::parLapplyLB(cl, files, read_one)
parallel::stopCluster(cl)
cat(sprintf("Read %d files in %.1f minutes.\n", length(files),
            as.numeric(difftime(Sys.time(), t0, units = "mins"))))

ok <- vapply(papers, inherits, logical(1), "scivrs_paper")
read_id <- vapply(papers, function(p) if (inherits(p, "scivrs_paper")) p$paper_id else NA_character_, "")
xml_doi <- vapply(papers, function(p) if (inherits(p, "scivrs_paper")) p$info$doi[1] else NA_character_, "")
problems <- data.frame(
  paper_id = ids,
  problem = ifelse(!ok, "not read",
             ifelse(read_id != ids, "paper id differs",
               ifelse(is.na(xml_doi) | tolower(xml_doi) != tolower(pdf_doi), "DOI differs", NA))),
  detail = ifelse(!ok, vapply(papers, function(p) if (is.character(p)) p[1] else "", ""),
                  ifelse(!is.na(xml_doi) & tolower(xml_doi) == tolower(pdf_doi), "",
                         paste("XML:", xml_doi, "PDF:", pdf_doi))))
problems <- problems[!is.na(problems$problem), ]
write.csv(problems, fail_file, row.names = FALSE)
cat(sprintf("%d papers read; %d not read; %d with another paper id; %d with another DOI (see %s).\n",
            sum(ok), sum(problems$problem == "not read"), sum(problems$problem == "paper id differs"),
            sum(problems$problem == "DOI differs"), fail_file))

xml_papers <- do.call(paperlist, papers[ok])
stopifnot(identical(names(xml_papers), ids[ok]))
saveRDS(xml_papers, out_file)
cat(sprintf("Saved %s (%.1f MB), %d papers, metacheck %s (%s).\n", out_file, file.size(out_file) / 1e6,
            length(xml_papers), packageVersion("metacheck"), utils::packageDescription("metacheck")[["RemoteSha"]]))
