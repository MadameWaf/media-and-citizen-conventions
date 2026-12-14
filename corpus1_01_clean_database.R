# =============================================================================
# Corpus 1 — a cleaned database for manual (re)coding
#
# From the Europresse HTML exports to two tables:
#   data/corpus1/articles_clean.csv    one row per article (metadata, convention,
#                                      phase, scope under rule 5)
#   data/corpus1/paragraphs_clean.csv  one row per paragraph = the coding unit,
#                                      with the flags that decide whether it is coded
#   data/corpus1/cleaning_log.csv      how many articles / paragraphs each step removes
#
# Put the Corpus 1 exports in data/europresse_corpus1/. The file name must END with the convention:
#   ...CCC.HTML -> C3, ...EFCC.HTML -> ELC, ...CTCC.HTML -> CTC
# Run with this folder as working directory.
# Packages: xml2, rvest, dplyr, tidyr, stringr, stringi, purrr, readr, tibble
# =============================================================================

# ---- SETTINGS: methodological decisions, report them in the paper -----------
input_dir <- "data/europresse_corpus1"
out_dir   <- "data/corpus1"

design_outlets  <- c("Le Monde", "Le Figaro", "Aujourd'hui en France")
keep_outlets    <- design_outlets  # Corpus 1: the three design outlets only
editions        <- c("print", "web")
file_convention <- c(CCC = "C3", EFCC = "ELC", CTCC = "CTC")
min_words       <- 0               # drop articles shorter than this (0 = keep all)
centred_min_par <- 3               # rule 5: paragraphs naming the convention for an article to be centred

# Convention calendar for the phase variable (edit: these dates are your choice)
calendar <- data.frame(
  convention_main = c("C3", "ELC", "CTC"),
  first_session   = as.Date(c("2019-10-04", "2022-12-09", "2025-06-20")),
  final_session   = as.Date(c("2020-06-19", "2023-03-31", "2025-11-21")),
  report_date     = as.Date(c("2020-06-21", "2023-04-02", "2025-11-23")))

# ---- packages and parser -----------------------------------------------------
pkgs <- c("xml2", "rvest", "dplyr", "tidyr", "stringr", "stringi", "purrr", "readr", "tibble")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing)
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(stringr); library(purrr); library(readr) })

NO_RUN <- TRUE; CODING_DIR <- "R"
eval(parse(file.path(CODING_DIR, "europresse_coding.R"), encoding = "UTF-8"))
params$file_convention <- file_convention
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

log_step <- function(log, step, arts, pars = NULL) {
  bind_rows(log, tibble(step = step, articles = nrow(arts),
                        paragraphs = if (is.null(pars)) NA_integer_ else nrow(pars)))
}

# ---- 1. parse, attribute, deduplicate ---------------------------------------
corp <- build_corpus(input_dir)      # parser: outlet, edition, date, convention, duplicates
arts <- corp$articles
log  <- tibble(step = "Parsed from Europresse", articles = nrow(arts) + nrow(corp$removed), paragraphs = NA_integer_)
log  <- log_step(log, "After removing duplicates (same outlet + title + date, or same opening)", arts)

# ---- 2. article-level filters -------------------------------------------------
arts <- arts |>
  mutate(names_convention = (mentions_C3 + mentions_ELC + mentions_CTC) >= 1,
         design_outlet    = media %in% design_outlets,
         outlet_group     = if_else(design_outlet, "design outlets", "other outlets"))

if (!is.null(keep_outlets)) arts <- filter(arts, media %in% keep_outlets)
log  <- log_step(log, "Outlets kept", arts)

arts <- filter(arts, edition %in% editions)
log  <- log_step(log, "Editions kept", arts)

arts <- filter(arts, !is.na(convention_main), !is.na(convention_file) | names_convention)
log  <- log_step(log, "Attributed to a convention", arts)

arts <- filter(arts, is.na(n_words) | n_words >= min_words)
log  <- log_step(log, sprintf("At least %d words", min_words), arts)

# Phase from the calendar
arts <- arts |>
  left_join(calendar, by = "convention_main") |>
  mutate(phase = case_when(
    is.na(date)                    ~ NA_character_,
    date <  first_session          ~ "1 before",
    date <  final_session          ~ "2 deliberation",
    date <= report_date + 7        ~ "3 report",
    TRUE                           ~ "4 aftermath")) |>
  select(-first_session, -final_session, -report_date)

# ---- 3. paragraphs: the coding unit ------------------------------------------
pars <- make_segments(arts) |>
  mutate(text = str_squish(text)) |>
  filter(text != "")
log  <- log_step(log, "Non-empty paragraphs", arts, pars)

conv_regex <- paste(c(convention_patterns,
                      "conventions? citoyennes?", "\\b(la|cette|leur) convention\\b", "conventionnel", "conventionne",
                      "tire(e|s|es)? au sort", "\\b150\\b", "\\bcese\\b"),
                    collapse = "|")
boiler_regex <- paste0("^(lire aussi|voir aussi|a lire|retrouvez|abonnez|newsletter|cet article|",
                       "photo|credit|\\(c\\)|copyright|https?://)")

pars <- pars |>
  mutate(norm        = tolower(asciify(text)),
         n_words_par = str_count(text, "\\S+"),
         # Rule 7: related-article links and boilerplate get no code
         boilerplate = str_detect(norm, boiler_regex),
         # Rule 7: headlines and intertitles (short, no closing punctuation) get no code
         heading     = n_words_par <= 8 & !str_detect(text, "[.!?:;\u00bb\"]\\s*$"),
         mentions_convention = str_detect(norm, regex(conv_regex, ignore_case = TRUE))) |>
  select(-norm)

# Rule 5: an article is convention-centred if its title names a convention or
# at least `centred_min_par` paragraphs mention it; then every paragraph is coded,
# otherwise only the paragraphs that mention it.
scope <- pars |>
  group_by(doc_id) |>
  summarise(par_mentioning = sum(mentions_convention), n_paragraphs = n(), .groups = "drop")
arts <- arts |>
  left_join(scope, by = "doc_id") |>
  mutate(title_names = str_detect(tolower(asciify(coalesce(title, ""))),
                                  regex(conv_regex, ignore_case = TRUE)),
         centred = title_names | par_mentioning >= centred_min_par)

pars <- pars |>
  left_join(select(arts, doc_id, centred), by = "doc_id") |>
  mutate(to_code = !boilerplate & !heading & (centred | mentions_convention),
         reason_not_coded = case_when(
           boilerplate ~ "rule 7: boilerplate or link",
           heading     ~ "rule 7: headline or intertitle",
           !(centred | mentions_convention) ~ "rule 5: article not centred, paragraph does not mention it",
           TRUE ~ NA_character_))

log <- bind_rows(log, tibble(step = "Paragraphs to code (rules 5 and 7)",
                             articles = n_distinct(pars$doc_id[pars$to_code]),
                             paragraphs = sum(pars$to_code)))

# ---- 4. checks to read before coding ------------------------------------------
cat("\n== Cleaning log ==\n");                     print(log, n = 20)
cat("\n== Articles by convention and outlet group ==\n"); print(count(arts, convention_main, outlet_group))
cat("\n== Articles by convention and phase ==\n");   print(count(arts, convention_main, phase))
to_check <- filter(arts, attribution_disagrees | convention_tie | is.na(date) | !centred)
cat(sprintf("\n== %d articles to check by hand (attribution disagreement, tie, no date, not centred) ==\n",
            nrow(to_check)))
print(select(to_check, doc_id, media, date, convention_file, convention_text, centred, title), n = 40)

# ---- 5. write -----------------------------------------------------------------
write_csv(select(arts, doc_id, media, outlet_group, edition, date, convention_main, phase,
                 n_words, n_paragraphs, par_mentioning, title_names, centred,
                 attribution_disagrees, convention_tie, title, source_file, europresse_id),
          file.path(out_dir, "articles_clean.csv"))
write_csv(select(pars, doc_id, para_id, n_words_par, mentions_convention, boilerplate, heading,
                 to_code, reason_not_coded, text),
          file.path(out_dir, "paragraphs_clean.csv"))
write_csv(log, file.path(out_dir, "cleaning_log.csv"))
write_csv(select(corp$removed, source_file, media, date, title), file.path(out_dir, "duplicates_removed.csv"))
cat("\nClean database written to", normalizePath(out_dir), "\n")

# ---- 6. blank manual coding sheet (independent recoding) ----------------------
CODES <- c("DE", "DP", "INC", "PI", "LAY", "ISS", "NOV", "PF")
sheet <- pars |>
  left_join(select(arts, doc_id, convention_main, media, date), by = "doc_id") |>
  arrange(match(convention_main, c("C3", "ELC", "CTC")), date, doc_id, para_id) |>
  transmute(doc_id, para_id, convention = convention_main, media, date,
            to_code = if_else(to_code, "yes", "no"), reason_not_coded, text)
for (cd in CODES) sheet[[cd]] <- NA_character_
sheet <- mutate(sheet, valence = NA_character_, uncertain = NA_character_, note = NA_character_)
write_csv(sheet, file.path(out_dir, "manual_coding_sheet.csv"), na = "")
if (requireNamespace("writexl", quietly = TRUE)) {
  writexl::write_xlsx(list(Coding = sheet, Articles = arts |> select(doc_id, media, date, convention_main, phase, title)),
                      file.path(out_dir, "manual_coding_sheet.xlsx"))
}
cat("Blank manual coding sheet written:", nrow(sheet), "paragraphs,", sum(sheet$to_code == "yes"), "to code\n")
