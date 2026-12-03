# Example data for the AlloMate user guide (docs/AlloMate_user_guide.Rmd)
#
# Writes four small text files to inst/extdata: a candidate list, a pedigree and
# two EBV files. The data are simulated and contain one case of every message
# AlloMate reports, so each of them can be shown and explained. Run from the
# package root:
#
#   source("data-raw/make_example_data.R")
#
# Base R only; the seed makes the files identical on every run.

set.seed(2026)
out_dir <- file.path("inst", "extdata")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

#### pedigree ####
# 6 sires (S001-S006) and 12 dams (D001-D012) with unknown parents (founders).
# Each sire is mated to two dams, and each of these 12 families has two
# offspring, a male and a female: 24 selection candidates (A001-A024).
# Candidates of one family are full sibs (kinship 0.25), candidates of the two
# families of a sire are half sibs (0.125), all other pairs are unrelated.
sires <- sprintf("S%03d", 1:6)
dams  <- sprintf("D%03d", 1:12)
fam   <- data.frame(sire = rep(sires, each = 2), dam = dams, stringsAsFactors = FALSE)

kids <- data.frame(
  id            = sprintf("A%03d", 1:24),
  male_parent   = rep(fam$sire, each = 2),
  female_parent = rep(fam$dam,  each = 2),
  sex           = rep(c("M", "F"), times = 12),
  stringsAsFactors = FALSE
)

founders <- data.frame(
  id = c(sires, dams), male_parent = "0", female_parent = "0",
  stringsAsFactors = FALSE
)

pedigree <- rbind(founders, kids[, c("id", "male_parent", "female_parent")])

# Cases for the pedigree status box:
#  - an exact duplicate row (A005 is listed twice)
#  - a circular reference (Z001 is recorded as its own male parent)
pedigree <- rbind(pedigree,
                  pedigree[pedigree$id == "A005", ],
                  data.frame(id = "Z001", male_parent = "Z001", female_parent = "0"))
rownames(pedigree) <- NULL

#### candidates ####
candidates <- kids[, c("id", "sex")]

#### EBVs ####
# Two traits on a similar scale. Breeding values follow the sire family, so the
# best candidates are relatives and Optimum Contribution Selection has to trade
# gain against inbreeding. Families of sires S001 and S002 are the best for Yield.
sire_eff_yield   <- c(S001 = 9, S002 = 7, S003 = 1, S004 = -2, S005 = -5, S006 = -8)
sire_eff_quality <- c(S001 = 4, S002 = -1, S003 = 5, S004 = 0, S005 = -3, S006 = -5)

ebv_for <- function(ids, sire_of, sire_eff, sd_within) {
  round(sire_eff[sire_of] + stats::rnorm(length(ids), 0, sd_within), 2)
}
cand_yield   <- ebv_for(kids$id, kids$male_parent, sire_eff_yield,   3)
cand_quality <- ebv_for(kids$id, kids$male_parent, sire_eff_quality, 2)

# Parents have EBVs too: AlloMate ignores EBVs of individuals that are not candidates
par_yield   <- round(stats::rnorm(18, 0, 4), 2)
par_quality <- round(stats::rnorm(18, 0, 3), 2)

ebv_yield   <- data.frame(ID = c(founders$id, kids$id), EBV = c(par_yield,   cand_yield))
ebv_quality <- data.frame(ID = c(founders$id, kids$id), EBV = c(par_quality, cand_quality))

# Case: A024 (a female candidate) has no EBV in any trait file, so AlloMate
# excludes it and says so.
ebv_yield   <- ebv_yield[ebv_yield$ID != "A024", ]
ebv_quality <- ebv_quality[ebv_quality$ID != "A024", ]

#### write ####
w <- function(x, f) utils::write.table(x, file.path(out_dir, f), sep = "\t",
                                       quote = FALSE, row.names = FALSE)
w(candidates, "example_candidates.txt")
w(pedigree,   "example_pedigree.txt")
w(ebv_yield,   "example_ebv_yield.txt")
w(ebv_quality, "example_ebv_quality.txt")
message("Example files written to ", out_dir)
