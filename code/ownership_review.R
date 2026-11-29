# Write data/review/ownership_review_data.csv: a check by hand of repo_check's ownership
# judgements (versions 2 and 3 of documentation/version_comparison.qmd).
#
# Two groups were read on 29 November 2026, each judgement against the sentence that names the
# repository, the deposit's own record (title, creators, date, related works, from
# repo_check$repo_metadata) and the paper's title and authors:
#   A  every judgement, in versions 2 and 3, of a repository with files in a paper whose answer
#      compared with Cooper et al. changed because of a repository set aside or newly found
#      (155 judgements);
#   B  in version 3, every other judgement that a repository with files is not the paper's own
#      (98 of 99), and a random 50 of the 1,914 judgements that it is (seed 2026).
# verdict: right, wrong, partly (the decision to keep or set aside the repository is right,
# the kind is not, e.g. a co-author's tool called a tool by others) or unclear.
# correct: the kind the repository should have had, for wrong and partly.
#
# NEEDS: the review set the judgements were read from, saved by the collection step in the
# session (own_review_set.rds); its rows are identified by `i`. Usage:
#   Rscript code/ownership_review.R path/to/own_review_set.rds

args <- commandArgs(TRUE)
R <- readRDS(args[1])
R <- R[order(R$i), ]
stopifnot(nrow(R) == 303)

exceptions <- data.frame(rbind(
  # group A, version 2
  c(18, "partly", "others_data", "Tuck et al.'s deposit for another paper; not by the paper's authors"),
  c(30, "partly", "own_earlier_code", "biomonitoR is co-author Laini's package (alexology)"),
  c(34, "wrong", "own_this", "the paper's own code and data, Hertzog et al. 2021, first author Hertzog"),
  c(38, "wrong", "others_data", "the PREDICTS database (Hudson et al.), reused, not deposited for this paper"),
  c(39, "wrong", "own_earlier_data", "a PREDICTS data release, reused, not deposited for this paper"),
  c(55, "wrong", "own_this", "the paper's analysis code, by first author Godlee"),
  c(56, "unclear", NA, "no record and no sentence; probably the paper's own data"),
  c(71, "wrong", "own_this", "the Zenodo record is titled 'Companion to MIEE article, Quilodran et al.'"),
  c(74, "unclear", NA, "co-author Weiss's package, from the reference list; whether it was made for this paper is not clear"),
  c(77, "wrong", "own_this", "the Zenodo release of the paper's own test, by first author Mikami"),
  c(78, "partly", "others_code", "the newspaper library is by others, not by the authors"),
  c(89, "wrong", "own_this", "the paper's own code; the sentence used is about PAMLr, whose address GROBID merged with this one"),
  c(92, "wrong", "own_this", "the release of EvoPhylo that this paper describes"),
  c(94, "wrong", "own_this", "the release of GIFT that this paper describes"),
  # group A, version 3
  c(101, "wrong", "others_code", "code adapted from K. Middleton; the sentence used is about building a phylogeny"),
  c(107, "wrong", "others_code", "P. Jordano's package, not an author of this paper"),
  c(112, "wrong", "others_code", "corrplot, a widely used R package by others"),
  c(115, "wrong", "others_data", "BioShifts, a database by Comte et al."),
  c(119, "wrong", "own_earlier_code", "example code of an earlier tutorial by co-author De Palma (2021)"),
  c(120, "wrong", "others_data", "the PREDICTS database (Hudson et al.), reused"),
  c(121, "wrong", "own_earlier_data", "a PREDICTS data release, reused"),
  c(122, "wrong", "own_earlier_code", "Natural England's PVA tool (Butler et al., 2020), used here"),
  c(126, "unclear", NA, "no record and no sentence; probably the paper's own data"),
  c(139, "wrong", "own_earlier_code", "code that accompanies an earlier paper of the authors (Balantic and Donovan 2019a)"),
  c(145, "wrong", "own_this", "the paper shares its logger's hardware and software design"),
  c(146, "unclear", NA, "from the reference list, no record"),
  c(147, "unclear", NA, "a Movebank deposit from the reference list, no record"),
  # group B, version 3
  c(183, "wrong", "own_this", "the first author's temperature data on Figshare, given as a supplement"),
  c(184, "wrong", "own_this", "the first author's thermal data on Figshare, named as the data supporting the analyses"),
  c(188, "wrong", "own_this", "the paper's code on Zenodo ('Relevant code is available on Zenodo')"),
  c(194, "wrong", "own_this", "'Data reported in the manuscript' (Lu, Wenglein, et al., 2024), first author Lu"),
  c(200, "wrong", "own_this", "the paper's data ('The data are available on Zenodo'), deposited by co-author Joly"),
  c(201, "wrong", "others_code", "P. Jordano's package, not an author of this paper"),
  c(202, "partly", "others_data", "Tuck et al.'s deposit for another paper; not by the paper's authors"),
  c(220, "wrong", "own_this", "co-author Fu's code for this study"),
  c(224, "wrong", "own_this", "the paper's code on Zenodo, by first author Raymond"),
  c(225, "partly", "own_earlier_code", "biomonitoR is co-author Laini's package (alexology)"),
  c(227, "wrong", "own_this", "the record is titled 'Data availability: <the paper's title>', by first author Palencia"),
  c(231, "wrong", "own_this", "the paper's own code and data, Hertzog et al. 2021, first author Hertzog"),
  c(234, "wrong", "own_this", "the paper's data, same title as the paper, by first author Carvalho"),
  c(260, "partly", "own_earlier_code", "minotaur is described in a paper by co-author Verity"),
  c(273, "unclear", NA, "a pipeline of the Palumbi laboratory; whether its author is among the authors is not clear"),
  c(275, "wrong", "own_this", "the package this paper presents, by first author Iannarilli"),
  c(277, "unclear", NA, "co-author Weiss's package, from the reference list; whether it was made for this paper is not clear"),
  c(278, "wrong", "own_this", "the website code of the system this paper presents, by co-author Signorelli"),
  c(284, "wrong", "own_this", "the Zenodo release of the paper's own test, by first author Mikami")
), stringsAsFactors = FALSE)
names(exceptions) <- c("i", "verdict", "correct", "note")
exceptions$i <- as.integer(exceptions$i)

notes_right <- c(
  "25" = "right: the data statement gives the DOI of another paper's deposit (palm civets, 10.1111/1365-2656.13663)",
  "213" = "right: the data statement gives the DOI of another paper's deposit (palm civets, 10.1111/1365-2656.13663)",
  "66" = "right: the data statement gives the DOI of another paper's deposit (Ergon et al., 10.1111/2041-210X.12133)",
  "26" = "right: the deposit belongs to the authors' earlier eLife paper",
  "221" = "right: the deposit belongs to the authors' earlier eLife paper",
  "27" = "right: the deposit belongs to an earlier paper of Frishkoff and Karp",
  "222" = "right: the deposit belongs to an earlier paper of Frishkoff and Karp",
  "20" = "right: the deposit belongs to the authors' earlier Ecology Letters paper",
  "207" = "right: the deposit belongs to the authors' earlier Ecology Letters paper",
  "33" = "right: the deposit belongs to the first author's earlier Ecology paper",
  "230" = "right: the deposit belongs to the first author's earlier Ecology paper",
  "142" = "right: the XML is the right article; data/bes.rds held another article's PDF under this DOI until 29 November 2026")

out <- data.frame(i = R$i, group = R$group, version = R$version, paper_id = R$paper_id, repo_url = R$repo_url,
                  source = R$source, ownership = R$ownership, ownership_reason = R$ownership_reason,
                  verdict = "right", correct = NA_character_, note = NA_character_)
m <- match(exceptions$i, out$i)
out$verdict[m] <- exceptions$verdict; out$correct[m] <- exceptions$correct; out$note[m] <- exceptions$note
k <- match(as.integer(names(notes_right)), out$i); out$note[k] <- notes_right
write.csv(out, "data/review/ownership_review_data.csv", row.names = FALSE, na = "")
print(table(out$group, out$verdict))
