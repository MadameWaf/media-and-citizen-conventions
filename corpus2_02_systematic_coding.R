# =============================================================================
# Corpus 2 — step 2: systematic coding with a reliability check
#
# Protocol (one round = steps A to F; repeat B–E after any rule change):
#   A. coding sheet for the main coder (every paragraph to code)
#   B. a stratified reliability sample, coded blind by a second coder
#   C. checks on both completed codings (format, coverage, rule violations)
#   D. reliability per code: % agreement, Cohen's kappa, Gwet's AC1,
#      Krippendorff's alpha with a bootstrap 95% CI resampling articles
#   E. disagreement file for reconciliation, then a master coding
#   F. analysis tables from the master coding, with the reliability attached
#
# Needs: data/corpus2/articles_clean.csv and paragraphs_clean.csv
#        (from corpus2_01_clean_database.R)
# Packages: dplyr, tidyr, stringr, purrr, readr (writexl optional: also writes .xlsx sheets)
# =============================================================================

# ---- SETTINGS -----------------------------------------------------------------
db_dir    <- "data/corpus2"
code_dir  <- file.path(db_dir, "coding")
out_dir   <- "output/corpus2"
round_id  <- 1                       # reliability round (raise after each rule change)
seed      <- 20261212                # report it: the sample must be reproducible
reliability_share <- 0.10            # share of paragraphs to double-code (0.10–0.20 is usual)
n_boot    <- 1000                    # bootstrap replicates for the alpha CI
alpha_ok  <- 0.80                    # Krippendorff: >= .80 reliable
alpha_min <- 0.667                   # .667–.80 tentative; below: revise the rule and recode

# Completed codings. Either one 0/1 column per code (DE ... PF) or one `codes`
# column with the codes separated by spaces; plus `valence` (+, -, +/- or \u00b1, blank).
coder_A_file <- file.path(code_dir, "coderA_claude.csv")        # main coder, every paragraph
coder_B_file <- file.path(code_dir, sprintf("coderB_round%d.csv", round_id))  # second coder, blind sheet; optional
reconciled_file <- file.path(code_dir, sprintf("reconciled_round%d.csv", round_id))  # optional

CODES  <- c("DE", "DP", "INC", "PI", "LAY", "ISS", "NOV", "PF")
LABELS <- c(DE = "Deliberativeness: exchange", DP = "Deliberativeness: process design and mandate",
            INC = "Inclusiveness", PI = "Public influence", LAY = "Lay citizens' involvement",
            ISS = "Issue-related", NOV = "Novelty", PF = "Public figures")
VALENCE <- c("", "+", "-", "+/-")   # "+/-" = both; "\u00b1" typed in a sheet is accepted

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(stringr); library(purrr); library(readr) })
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(code_dir, showWarnings = FALSE, recursive = TRUE)
has_xlsx <- requireNamespace("writexl", quietly = TRUE)

arts <- read_csv(file.path(db_dir, "articles_clean.csv"), show_col_types = FALSE)
pars <- read_csv(file.path(db_dir, "paragraphs_clean.csv"), show_col_types = FALSE) |>
  left_join(select(arts, doc_id, media, outlet_group, convention_main, phase), by = "doc_id")
to_code <- filter(pars, to_code)

# ---- helpers -------------------------------------------------------------------
write_sheet <- function(df, path_stem) {
  write_csv(df, paste0(path_stem, ".csv"), na = "")
  if (has_xlsx) {
    writexl::write_xlsx(list(Coding = df,
                             Codebook = tibble(code = CODES, label = unname(LABELS[CODES]))),
                        paste0(path_stem, ".xlsx"))
  }
}

blank_sheet <- function(p) {
  p |>
    transmute(doc_id, para_id, convention_main, media, text) |>
    bind_cols(as_tibble(setNames(rep(list(NA_integer_), length(CODES)), CODES))) |>
    mutate(valence = NA_character_, uncertain = NA_character_, note = NA_character_)
}

# Reads a completed coding in either format; returns doc_id, para_id, one logical
# column per code, valence, uncertain
read_coding <- function(file) {
  x <- read_csv(file, show_col_types = FALSE, col_types = cols(.default = "c"))
  x <- mutate(x, para_id = as.integer(para_id))
  if ("codes" %in% names(x)) {
    tok <- str_split(str_squish(coalesce(x$codes, "")), " ")
    for (cd in CODES) x[[cd]] <- map_lgl(tok, ~ cd %in% str_remove(.x, "\\?$"))
    x$uncertain <- map_lgl(tok, ~ any(str_detect(.x, "\\?$")))
  } else {
    for (cd in CODES) x[[cd]] <- str_trim(tolower(coalesce(x[[cd]], ""))) %in% c("1", "x", "true", "oui", "yes")
    x$uncertain <- str_trim(tolower(coalesce(x$uncertain, ""))) %in% c("1", "x", "true", "oui", "yes")
  }
  x$valence <- coalesce(x$valence, "") |> str_trim() |>
    str_replace_all("\u2212|\u2013", "-") |> str_replace_all("^(\u00b1|\\+-|-\\+|\\+ ?/ ?-)$", "+/-")
  select(x, doc_id, para_id, all_of(CODES), valence, uncertain)
}

check_coding <- function(x, who, expected) {
  key <- paste(x$doc_id, x$para_id)
  issues <- bind_rows(
    tibble(issue = "duplicate paragraph", key = key[duplicated(key)]),
    tibble(issue = "paragraph not in the clean database",
           key = setdiff(key, paste(pars$doc_id, pars$para_id))),
    tibble(issue = "invalid valence value", key = key[!x$valence %in% VALENCE]),
    tibble(issue = "valence with no code", key = key[x$valence != "" & rowSums(x[CODES]) == 0]),
    tibble(issue = "coded although rule 5 or 7 says no code",
           key = key[rowSums(x[CODES]) > 0 & key %in% paste(pars$doc_id, pars$para_id)[!pars$to_code]]),
    if (!is.null(expected)) tibble(issue = "paragraph to code is missing",
                                   key = setdiff(expected, key)))
  if (nrow(issues)) issues$coder <- who
  issues
}

# Agreement statistics for two binary vectors
kappa_bin <- function(x, y) { po <- mean(x == y); p1 <- mean(x); p2 <- mean(y)
  pe <- p1 * p2 + (1 - p1) * (1 - p2); if (pe == 1) NA_real_ else (po - pe) / (1 - pe) }
ac1_bin   <- function(x, y) { po <- mean(x == y); pm <- (mean(x) + mean(y)) / 2
  pe <- 2 * pm * (1 - pm); if (pe == 1) NA_real_ else (po - pe) / (1 - pe) }
# Krippendorff's alpha, nominal, two coders, no missing data (any number of categories)
kalpha_nominal <- function(x, y) {
  v <- c(as.character(x), as.character(y)); n <- length(v)
  nc <- table(v); if (length(nc) < 2) return(NA_real_)
  d_obs <- 2 * sum(as.character(x) != as.character(y))     # off-diagonal coincidences
  d_exp <- sum(nc)^2 - sum(nc^2)                            # sum over c != k of n_c n_k
  1 - (n - 1) * d_obs / d_exp
}
boot_ci <- function(df, stat, B = n_boot) {
  ids <- unique(df$doc_id); by_doc <- split(seq_len(nrow(df)), df$doc_id)
  reps <- replicate(B, { s <- unlist(by_doc[sample(ids, length(ids), replace = TRUE)]); stat(df[s, ]) })
  quantile(reps, c(0.025, 0.975), na.rm = TRUE)
}

# =============================================================================
# A. Coding sheet for the main coder
# =============================================================================
write_sheet(blank_sheet(to_code), file.path(code_dir, "coding_sheet_main"))
write_csv(filter(pars, !to_code) |> select(doc_id, para_id, reason_not_coded, text),
          file.path(code_dir, "paragraphs_not_coded.csv"))
cat(sprintf("A. Main coding sheet: %d paragraphs in %d articles (%d paragraphs left uncoded by rules 5 and 7)\n",
            nrow(to_code), n_distinct(to_code$doc_id), sum(!pars$to_code)))

# =============================================================================
# B. Stratified reliability sample (whole articles, convention x outlet group)
# =============================================================================
set.seed(seed + round_id)
# Articles double-coded in earlier rounds (blind sheets or second-coder files) are not drawn again
previous <- unlist(map(seq_len(round_id - 1), function(k) {
  f <- file.path(code_dir, c(sprintf("coding_sheet_blind_round%d.csv", k), sprintf("coderB_round%d.csv", k)))
  unlist(map(f[file.exists(f)], ~ read_csv(.x, show_col_types = FALSE, col_select = "doc_id")$doc_id))
}))
strata <- to_code |>
  filter(!doc_id %in% previous) |>
  count(convention_main, outlet_group, doc_id, name = "n_par") |>
  group_by(convention_main, outlet_group) |>
  mutate(target = max(1, round(reliability_share * sum(n_par)))) |>
  slice_sample(prop = 1) |>                        # random order within the stratum
  mutate(cum = cumsum(n_par)) |>
  filter(cum - n_par < target) |>                  # articles until the target is reached
  ungroup()
sample_pars <- semi_join(to_code, strata, by = "doc_id") |> slice_sample(prop = 1) |>
  arrange(match(doc_id, unique(doc_id)), para_id)  # articles in random order, paragraphs in order
write_sheet(blank_sheet(sample_pars), file.path(code_dir, sprintf("coding_sheet_blind_round%d", round_id)))
write_csv(count(strata, convention_main, outlet_group, name = "articles") |>
            left_join(count(sample_pars, convention_main, outlet_group, name = "paragraphs"),
                      by = c("convention_main", "outlet_group")),
          file.path(out_dir, sprintf("B_reliability_sample_round%d.csv", round_id)))
cat(sprintf("B. Blind sheet for round %d: %d paragraphs in %d articles (seed %d)\n",
            round_id, nrow(sample_pars), n_distinct(sample_pars$doc_id), seed + round_id))
cat("   The second coder codes this sheet without seeing the main coding.\n")

# Stop here until the main coding exists; the second coding is optional
if (!file.exists(coder_A_file)) {
  stop("Fill in the main coding sheet, save it as coder_A_file, then run again.")
}
has_B <- file.exists(coder_B_file)
if (!has_B) cat("\nNo second coding yet: steps D and E (reliability, reconciliation) are skipped.\n")

# =============================================================================
# C. Checks on the completed codings
# =============================================================================
A <- read_coding(coder_A_file)
issues <- check_coding(A, "A", paste(to_code$doc_id, to_code$para_id))
if (has_B) {
  B <- read_coding(coder_B_file)
  issues <- bind_rows(issues, check_coding(B, "B", NULL))
}
write_csv(issues, file.path(out_dir, sprintf("C_coding_issues_round%d.csv", round_id)))
cat("\nC. Coding issues (fix before reporting):\n"); print(count(issues, coder, issue))

# =============================================================================
# D. Reliability on the paragraphs both coders coded
# =============================================================================
rel <- NULL
if (has_B) {
dc <- inner_join(A, B, by = c("doc_id", "para_id"), suffix = c("_A", "_B"))
cat(sprintf("\nD. Double-coded: %d paragraphs in %d articles\n", nrow(dc), n_distinct(dc$doc_id)))

rel <- map_dfr(CODES, function(cd) {
  a <- dc[[paste0(cd, "_A")]]; b <- dc[[paste0(cd, "_B")]]
  ci <- boot_ci(dc, function(d) kalpha_nominal(d[[paste0(cd, "_A")]], d[[paste0(cd, "_B")]]))
  tibble(code = cd, label = LABELS[[cd]], coder_A = sum(a), coder_B = sum(b), both = sum(a & b),
         pct_agree = round(100 * mean(a == b), 1),
         kappa = round(kappa_bin(a, b), 2), gwet_ac1 = round(ac1_bin(a, b), 2),
         k_alpha = round(kalpha_nominal(a, b), 2),
         alpha_ci_low = round(ci[1], 2), alpha_ci_high = round(ci[2], 2))
})
val_ci <- boot_ci(dc, function(d) kalpha_nominal(d$valence_A, d$valence_B))
rel <- bind_rows(rel, tibble(
  code = "VAL", label = "Valence (none, +, -, +/-)",
  coder_A = sum(dc$valence_A != ""), coder_B = sum(dc$valence_B != ""),
  both = sum(dc$valence_A != "" & dc$valence_B != ""),
  pct_agree = round(100 * mean(dc$valence_A == dc$valence_B), 1),
  kappa = NA_real_, gwet_ac1 = NA_real_,
  k_alpha = round(kalpha_nominal(dc$valence_A, dc$valence_B), 2),
  alpha_ci_low = round(val_ci[1], 2), alpha_ci_high = round(val_ci[2], 2))) |>
  mutate(decision = case_when(is.na(k_alpha) ~ "too rare to assess",
                              k_alpha >= alpha_ok ~ "reliable",
                              k_alpha >= alpha_min ~ "tentative: report with caution",
                              TRUE ~ "unreliable: revise the rule, recode, new round"))
write_csv(rel, file.path(out_dir, sprintf("D_reliability_round%d.csv", round_id)))
print(select(rel, code, coder_A, coder_B, pct_agree, kappa, gwet_ac1, k_alpha, alpha_ci_low, alpha_ci_high, decision),
      width = Inf)
cat(sprintf("   Mean over the 8 codes: kappa %.2f, AC1 %.2f, alpha %.2f\n",
            mean(rel$kappa[1:8], na.rm = TRUE), mean(rel$gwet_ac1[1:8], na.rm = TRUE),
            mean(rel$k_alpha[1:8], na.rm = TRUE)))
cat("   Asymmetry (one coder uses a code far more) points to a scope rule, not to chance.\n")

# =============================================================================
# E. Disagreements -> reconciliation -> master coding
# =============================================================================
to_str <- function(d, sfx) apply(d[paste0(CODES, sfx)], 1, function(r) paste(CODES[as.logical(r)], collapse = " "))
disagree <- dc |>
  mutate(codes_A = to_str(dc, "_A"), codes_B = to_str(dc, "_B")) |>
  filter(codes_A != codes_B | valence_A != valence_B) |>
  mutate(differ_on = map2_chr(str_split(codes_A, " "), str_split(codes_B, " "), function(a, b) {
           a <- a[a != ""]; b <- b[b != ""]
           paste(c(setdiff(union(a, b), intersect(a, b)),
                   if (identical(a, b)) "valence only" else NULL), collapse = " ") }),
         reconciled_codes = NA_character_, reconciled_valence = NA_character_, rule_applied = NA_character_) |>
  left_join(select(pars, doc_id, para_id, text), by = c("doc_id", "para_id")) |>
  select(doc_id, para_id, codes_A, valence_A, codes_B, valence_B, differ_on,
         reconciled_codes, reconciled_valence, rule_applied, text)
write_csv(disagree, file.path(code_dir, sprintf("disagreements_round%d.csv", round_id)), na = "")
cat(sprintf("\nE. %d disagreeing paragraphs written for reconciliation (fill reconciled_codes / _valence,",
            nrow(disagree)), "\n   save as", reconciled_file, ")\n")
print(sort(table(unlist(str_split(disagree$differ_on, " "))), decreasing = TRUE))

}

master <- A
if (file.exists(reconciled_file)) {
  rec <- read_csv(reconciled_file, show_col_types = FALSE, col_types = cols(.default = "c")) |>
    filter(!is.na(reconciled_codes) | !is.na(reconciled_valence)) |>
    transmute(doc_id, para_id = as.integer(para_id), codes = coalesce(reconciled_codes, ""),
              valence = coalesce(reconciled_valence, ""))
  tmp <- tempfile(fileext = ".csv"); write_csv(rec, tmp); rec <- read_coding(tmp)
  master <- rows_update(master, select(rec, -uncertain), by = c("doc_id", "para_id"), unmatched = "ignore")
  cat(sprintf("   %d reconciled paragraphs applied to the master coding\n", nrow(rec)))
} else {
  cat("   No reconciliation file yet: the master coding is the main coder's.\n")
}
write_csv(master, file.path(out_dir, "E_master_coding.csv"))

# =============================================================================
# F. Analysis tables from the master coding
# =============================================================================
m <- master |>
  semi_join(to_code, by = c("doc_id", "para_id")) |>
  left_join(select(arts, doc_id, media, outlet_group, convention_main, phase, n_words), by = "doc_id")

share_tab <- function(d, ...) {
  d |> group_by(...) |>
    summarise(paragraphs = n(), articles = n_distinct(doc_id),
              across(all_of(CODES), ~ round(100 * mean(.x), 1)), .groups = "drop")
}
art_tab <- function(d, ...) {
  d |> group_by(..., doc_id) |> summarise(across(all_of(CODES), any), .groups = "drop") |>
    group_by(...) |> summarise(articles = n(), across(all_of(CODES), ~ round(100 * mean(.x), 1)), .groups = "drop")
}
art_val <- m |> group_by(convention_main, doc_id) |>
  summarise(valence = { v <- setdiff(unique(valence), "")
    if (!length(v)) "none" else if ("+/-" %in% v || all(c("+", "-") %in% v)) "mixed"
    else if ("+" %in% v) "positive" else "negative" }, .groups = "drop") |>
  count(convention_main, valence) |> pivot_wider(names_from = valence, values_from = n, values_fill = 0)

tables <- list(
  F1_article_shares_convention   = art_tab(m, convention_main),
  F2_paragraph_shares_convention = share_tab(m, convention_main),
  F3_paragraph_shares_outlets    = share_tab(m, convention_main, outlet_group),
  F4_paragraph_shares_phase      = share_tab(m, convention_main, phase),
  F5_article_valence             = art_val)
iwalk(tables, ~ write_csv(.x, file.path(out_dir, paste0(.y, ".csv"))))
cat("\nF. Paragraph shares by convention (%):\n"); print(tables$F2_paragraph_shares_convention, width = Inf)

if (!is.null(rel)) {
  unreliable <- rel$code[rel$decision != "reliable"]
  cat("\nReport these codes with their reliability; do not interpret differences smaller than the",
      "\ndisagreement rate for:", paste(unreliable, collapse = ", "), "\n")
} else {
  cat("\nNo reliability measured yet: these tables rest on one coder.\n")
}
cat("Tables written to", normalizePath(out_dir), "\n")
