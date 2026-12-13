# =============================================================================
# Media coverage of French citizens' assemblies (C3, ELC, CTC)
# Mixed-method workflow: open coding -> attributes -> final codebook ->
# human / Claude agreement
#
# Inputs (folder data/, next to this script):
#   corpus1_articles.csv     doc_id, media, date, convention_main, title (62 articles)
#   taguette_highlights.csv  your Taguette highlights, located in their paragraph
#                            (id, doc_id, para_id, tag, content)
#   tag_map.csv              open tag -> open category -> final code
#                            (edit this file to change how a tag is allocated)
#   corpus1_claude_final.csv Claude's exhaustive coding of the 853 paragraphs
#                            with the final codebook (codes, valence)
#   double_coding.csv        92 paragraphs (10 articles) coded blind by you and
#                            by Claude (key = doc_id|para_id)
#
# Outputs: folder output/ (CSV tables)
# Packages: readr, dplyr, tidyr, stringr, purrr
# =============================================================================
setwd("/Users/evamontford/Documents/Cours/MP_Media-and-Politics/methods_r")
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(stringr); library(purrr)
})

data_dir <- "data"
out_dir  <- "output"
dir.create(out_dir, showWarnings = FALSE)

CODES  <- c("DE", "DP", "INC", "PI", "LAY", "ISS", "NOV", "PF")
LABELS <- c(DE  = "Deliberativeness: exchange",
            DP  = "Deliberativeness: process design and mandate",
            INC = "Inclusiveness",
            PI  = "Public influence",
            LAY = "Lay citizens' involvement",
            ISS = "Issue-related",
            NOV = "Novelty",
            PF  = "Public figures")
CONV <- c("C3", "ELC", "CTC")

# Splits a space-separated code string into one logical column per code
codes_to_wide <- function(df, col = "codes", prefix = "") {
  for (cd in CODES) {
    df[[paste0(prefix, cd)]] <- map_lgl(str_split(df[[col]], "\\s+"), ~ cd %in% .x)
  }
  df
}

# -----------------------------------------------------------------------------
# 0. Corpus 1: composition (limitation 1: weight of Le Monde)
# -----------------------------------------------------------------------------
articles <- read_csv(file.path(data_dir, "corpus1_articles.csv"), show_col_types = FALSE) |>
  mutate(convention_main = factor(convention_main, levels = CONV))

composition <- articles |>
  count(convention_main, media) |>
  pivot_wider(names_from = media, values_from = n, values_fill = 0) |>
  mutate(Total = rowSums(across(-convention_main)))

le_monde_share <- articles |>
  group_by(convention_main) |>
  summarise(n_articles = n(),
            le_monde_pct = round(100 * mean(media == "Le Monde"), 1), .groups = "drop")

cat("\n== Corpus 1 composition ==\n"); print(composition)
cat("\nShare of Le Monde articles by convention:\n"); print(le_monde_share)

# -----------------------------------------------------------------------------
# 1. Qualitative step: open coding in Taguette, paragraph as unit
# -----------------------------------------------------------------------------
highlights <- read_csv(file.path(data_dir, "taguette_highlights.csv"), show_col_types = FALSE)
tag_map    <- read_csv(file.path(data_dir, "tag_map.csv"), show_col_types = FALSE)

unmapped <- setdiff(unique(highlights$tag), tag_map$tag)
if (length(unmapped) > 0) {
  warning("Tags with no code in tag_map.csv: ", paste(unmapped, collapse = "; "))
}

open_coding <- highlights |>
  left_join(tag_map, by = "tag") |>
  left_join(select(articles, doc_id, media, convention_main), by = "doc_id")

# How the open tags were grouped into attributes
tags_per_code <- open_coding |>
  group_by(code, open_category) |>
  summarise(n_tags = n_distinct(tag), n_highlights = n(), .groups = "drop") |>
  arrange(code)

# Paragraph level: one row per coded paragraph, codes pooled across highlights
open_par <- open_coding |>
  filter(code %in% c(CODES, "VAL")) |>
  distinct(doc_id, para_id, convention_main, code) |>
  mutate(value = TRUE) |>
  pivot_wider(names_from = code, values_from = value, values_fill = FALSE)

# Share of articles where each attribute was used at least once (all 62 articles
# as denominator: articles you did not highlight count as absent)
open_article_shares <- open_par |>
  group_by(doc_id, convention_main) |>
  summarise(across(any_of(c(CODES, "VAL")), any), .groups = "drop") |>
  right_join(select(articles, doc_id, convention_main), by = c("doc_id", "convention_main")) |>
  mutate(across(any_of(c(CODES, "VAL")), ~ coalesce(.x, FALSE))) |>
  group_by(convention_main) |>
  summarise(n_articles = n(), across(any_of(c(CODES, "VAL")), ~ round(100 * mean(.x), 1)),
            .groups = "drop")

cat("\n== Step 1: open coding (Taguette) ==\n")
cat("Highlights:", nrow(highlights), "| tags:", n_distinct(highlights$tag),
    "| articles highlighted:", n_distinct(highlights$doc_id), "of", nrow(articles), "\n")
print(open_article_shares)

# -----------------------------------------------------------------------------
# 2. Systematic step: the final codebook applied to every paragraph
# -----------------------------------------------------------------------------
final <- read_csv(file.path(data_dir, "corpus1_claude_final.csv"),
                  show_col_types = FALSE, col_types = cols(.default = "c")) |>
  mutate(para_id = as.integer(para_id),
         codes   = coalesce(codes, ""),
         valence = coalesce(valence, "")) |>
  codes_to_wide() |>
  left_join(select(articles, doc_id, media, convention_main), by = "doc_id")

paragraph_shares <- final |>
  group_by(convention_main) |>
  summarise(n_paragraphs = n(), across(all_of(CODES), ~ round(100 * mean(.x), 1)),
            no_code = round(100 * mean(codes == ""), 1), .groups = "drop")

article_shares <- final |>
  group_by(convention_main, doc_id) |>
  summarise(across(all_of(CODES), any), .groups = "drop") |>
  group_by(convention_main) |>
  summarise(n_articles = n(), across(all_of(CODES), ~ round(100 * mean(.x), 1)), .groups = "drop")

# Article valence: mixed = both signs, or a "\u00b1" (mixed) paragraph
article_valence <- final |>
  group_by(convention_main, doc_id) |>
  summarise(valence = {
    v <- setdiff(unique(valence), "")
    if (length(v) == 0) "none"
    else if ("\u00b1" %in% v || all(c("+", "-") %in% v)) "mixed"
    else if ("+" %in% v) "positive" else "negative"
  }, .groups = "drop") |>
  count(convention_main, valence) |>
  pivot_wider(names_from = valence, values_from = n, values_fill = 0)

cat("\n== Step 2: final codebook, exhaustive coding ==\n")
cat("Article shares (%):\n");   print(article_shares)
cat("Paragraph shares (%):\n"); print(paragraph_shares)
cat("Article valence:\n");      print(article_valence)

# -----------------------------------------------------------------------------
# 3. Reliability: your blind coding vs Claude's (limitation 2: one human coder)
# -----------------------------------------------------------------------------
# Cohen's kappa and Gwet's AC1 for one binary code
agreement_binary <- function(x, y) {
  n  <- length(x)
  po <- mean(x == y)
  p1 <- mean(x); p2 <- mean(y)
  pe_k  <- p1 * p2 + (1 - p1) * (1 - p2)
  pi_m  <- (p1 + p2) / 2
  pe_ac <- 2 * pi_m * (1 - pi_m)
  tibble(n = n, human = sum(x), claude = sum(y), both = sum(x & y),
         human_only = sum(x & !y), claude_only = sum(!x & y),
         pct_agree = round(100 * po, 1),
         kappa     = if (pe_k  < 1) round((po - pe_k)  / (1 - pe_k),  2) else NA_real_,
         gwet_ac1  = if (pe_ac < 1) round((po - pe_ac) / (1 - pe_ac), 2) else NA_real_)
}

dc <- read_csv(file.path(data_dir, "double_coding.csv"),
               show_col_types = FALSE, col_types = cols(.default = "c")) |>
  mutate(across(everything(), ~ coalesce(.x, ""))) |>
  codes_to_wide("human",  "h_") |>
  codes_to_wide("claude", "c_")

agreement <- map_dfr(CODES, function(cd) {
  agreement_binary(dc[[paste0("h_", cd)]], dc[[paste0("c_", cd)]]) |>
    mutate(code = cd, label = LABELS[[cd]], .before = 1)
})

# Valence: presence of an evaluation, then sign where both coded one
val_presence <- agreement_binary(dc$human_valence != "", dc$claude_valence != "") |>
  mutate(code = "VAL", label = "Valence (presence)", .before = 1)
both_val  <- dc |> filter(human_valence != "", claude_valence != "")
sign_agree <- if (nrow(both_val) > 0) round(100 * mean(both_val$human_valence == both_val$claude_valence), 1) else NA

summary_agreement <- tibble(
  n_paragraphs = nrow(dc),
  n_articles   = n_distinct(str_extract(dc$key, "^[^|]+")),
  mean_kappa   = round(mean(agreement$kappa,    na.rm = TRUE), 2),
  mean_ac1     = round(mean(agreement$gwet_ac1, na.rm = TRUE), 2),
  valence_sign_agree_pct = sign_agree)

cat("\n== Step 3: human vs Claude agreement ==\n")
print(bind_rows(agreement, val_presence) |> select(code, human, claude, both, pct_agree, kappa, gwet_ac1))
print(summary_agreement)
cat("Kappa is low where a code is rare or one coder uses it far more (prevalence and bias);",
    "\nAC1 is less sensitive to prevalence. Report both.\n")

# -----------------------------------------------------------------------------
# 4. Save
# -----------------------------------------------------------------------------
write_csv(composition,          file.path(out_dir, "0_corpus1_composition.csv"))
write_csv(le_monde_share,       file.path(out_dir, "0_le_monde_share.csv"))
write_csv(tags_per_code,        file.path(out_dir, "1_open_tags_per_code.csv"))
write_csv(open_article_shares,  file.path(out_dir, "1_open_coding_article_shares.csv"))
write_csv(article_shares,       file.path(out_dir, "2_final_article_shares.csv"))
write_csv(paragraph_shares,     file.path(out_dir, "2_final_paragraph_shares.csv"))
write_csv(article_valence,      file.path(out_dir, "2_final_article_valence.csv"))
write_csv(bind_rows(agreement, val_presence), file.path(out_dir, "3_agreement_by_code.csv"))
write_csv(summary_agreement,    file.path(out_dir, "3_agreement_summary.csv"))
cat("\nTables written to", normalizePath(out_dir), "\n")
