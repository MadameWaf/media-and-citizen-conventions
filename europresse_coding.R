# =============================================================================
# europresse_coding.R
# Parse Europresse HTML exports and code them with the codebook dictionary.
#
# Usage (terminal):
#   Rscript europresse_coding.R <folder_with_europresse_html> <output_folder>
# Usage (RStudio): set `input_dir` and `output_dir` below and source the file.
#
# Outputs (in output_folder):
#   articles.csv                 one row per article (metadata + convention attribution)
#   segments.csv                 one row per paragraph (unit of coding)
#   coded_segments.csv           one row per paragraph x code (dictionary hits + matched strings)
#   article_code_matrix.csv      article x code (number of paragraphs coded)
#   article_category_matrix.csv  article x category (0/1)
#   summary_by_media_convention.csv  category coverage by outlet x convention
#   taguette_import/             one .txt per article, paragraphs numbered [§n],
#                                to code manually in Taguette (validation sample)
#   duplicates_removed.csv       articles dropped as duplicates
# =============================================================================

suppressPackageStartupMessages({
  library(xml2); library(rvest); library(dplyr); library(tidyr)
  library(stringr); library(stringi); library(purrr); library(readr); library(tibble)
})

# ---- paths -----------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1 || !exists("input_dir"))  input_dir  <- if (length(args) >= 1) args[1] else "data/europresse"
if (length(args) >= 2 || !exists("output_dir")) output_dir <- if (length(args) >= 2) args[2] else "output"

script_dir <- if (exists("CODING_DIR")) CODING_DIR else tryCatch(dirname(normalizePath(sys.frame(1)$ofile)),
                       error = function(e) {
                         f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
                         if (length(f)) dirname(normalizePath(sub("^--file=", "", f[1]))) else "."
                       })
eval(parse(file.path(script_dir, "codebook_dictionary.R"), encoding = "UTF-8"))

# ---- parameters (YOUR decisions: see README) -------------------------------
params <- list(
  # Export file -> convention. Each Europresse export is one convention query, so the
  # file is the most reliable attribution. Matched on the END of the file name
  # (e.g. "Presse - CCC.html"). Set to NULL to attribute from the text only.
  file_convention = c(CCC = "C3", EFCC = "ELC", CTCC = "CTC"),
  # Outlets of the research design. Others are kept in articles.csv (flag
  # in_design_outlets) but excluded from the coding unless set to NULL.
  design_outlets = c("Le Monde", "Le Figaro", "Aujourd'hui en France"),
  # Editions kept: "print", "web" or both. Europresse returns the web version of an
  # article separately from its print version (different date, title and lead), so
  # they are NOT caught as duplicates. Mixing them changes counts and paragraph shares.
  editions = c("print", "web"),
  min_convention_mentions = 1,   # text-only mode: article kept if it names a convention >= n times
  dedup_prefix_chars      = 300, # near-duplicate test on first n characters of body
  extract_chars           = 400  # length of paragraph extract in coded_segments.csv
)

# Environment switch: ALL_OUTLETS=1 Rscript europresse_coding.R ... codes every outlet
if (nzchar(Sys.getenv("ALL_OUTLETS"))) params$design_outlets <- NULL

# =============================================================================
# 1. Helpers
# =============================================================================
asciify <- function(x) {
  x <- str_replace_all(x, "[’‘ʼ`]", "'")
  x <- str_replace_all(x, "[«»“”]", "\"")   # all quotes -> "
  x <- stri_trans_general(x, "Latin-ASCII")
  str_squish(x)
}

first_text <- function(node, selectors) {
  for (s in selectors) {
    el <- html_element(node, s)
    if (length(el) && !inherits(el, "xml_missing")) {
      t <- str_squish(html_text2(el))
      if (!is.na(t) && nzchar(t)) return(t)
    }
  }
  NA_character_
}

fr_months <- c(janvier = 1, fevrier = 2, mars = 3, avril = 4, mai = 5, juin = 6,
               juillet = 7, aout = 8, septembre = 9, octobre = 10, novembre = 11,
               decembre = 12)

parse_fr_date <- function(header, docid) {
  h <- tolower(asciify(coalesce(header, "")))
  m <- str_match(h, "(\\d{1,2})(?:er)? (janvier|fevrier|mars|avril|mai|juin|juillet|aout|septembre|octobre|novembre|decembre) (\\d{4})")
  d <- if (!is.na(m[1, 1])) {
    as.Date(sprintf("%s-%02d-%02d", m[1, 4], fr_months[[m[1, 3]]], as.integer(m[1, 2])))
  } else as.Date(NA)
  if (is.na(d) && !is.na(docid)) {
    k <- str_match(docid, "(19|20)(\\d{2})(\\d{2})(\\d{2})")
    if (!is.na(k[1, 1])) d <- as.Date(k[1, 1], format = "%Y%m%d")
  }
  d
}

normalise_media <- function(x) {
  y <- tolower(asciify(coalesce(x, "")))
  clean <- str_squish(str_remove_all(coalesce(x, ""),
                     "\\(site web\\)|, no\\. ?\\d+.*$| ;.*$|Edition principale|INFORMATIONS GENERALES|00TOUTES"))
  case_when(
    str_detect(y, "monde diplomatique") ~ "Le Monde diplomatique",
    str_detect(y, "le monde|lemonde")  ~ "Le Monde",
    str_detect(y, "figaro")            ~ "Le Figaro",
    str_detect(y, "aujourd'?hui en france") ~ "Aujourd'hui en France",
    str_detect(y, "parisien")          ~ "Le Parisien",   # kept separate on purpose
    str_detect(y, "^ouest-france")     ~ "Ouest-France",
    str_detect(y, "^sud ouest")        ~ "Sud Ouest",
    str_detect(y, "^les echos")        ~ "Les Echos",
    str_detect(y, "^la tribune")       ~ "La Tribune",
    str_detect(y, "^liberation")       ~ "Libération",
    str_detect(y, "^la croix")         ~ "La Croix",
    str_detect(y, "^afp")              ~ "AFP",
    str_detect(y, "^la nouvelle republique") ~ "La Nouvelle République",
    str_detect(y, "^le point")         ~ "Le Point",
    TRUE ~ clean
  )
}

boilerplate <- regex(paste(
  "^\\(?c\\)? ?\\d{4}|^©", "tous droits reserves", "cet article est paru dans",
  "^note\\(s\\)", "^illustration\\(s\\)", "^[^a-z]*lire aussi", "^a voir aussi", "^voir aussi",
  "^retrouvez", "^abonnez-vous", "cdata\\[", "^-{4,}", "club le figaro", "^propos recueillis par",
  sep = "|"), ignore_case = TRUE)
# Everything after these markers is a list of teasers to other articles (web editions)
teaser_marker <- regex("^(la redaction vous conseille|sur le meme sujet)", ignore_case = TRUE)
min_paragraph_words <- 5   # shorter paragraphs = bylines, subheadings, captions

# =============================================================================
# 2. Parsing Europresse HTML
# =============================================================================
parse_article_node <- function(node, file, idx) {
  docid  <- first_text(node, c(".publiC-lblNodoc", ".rdp__lblNodoc", ".DocNumber"))
  media  <- first_text(node, c(".rdp__DocPublicationName", "span.DocPublicationName",
                               ".DocPublicationName", ".source-name"))
  header <- first_text(node, c(".rdp__DocHeader", "span.DocHeader", ".DocHeader", "header"))
  title  <- first_text(node, c(".titreArticleVisu", ".titreArticle", ".rdp__articletitle",
                               "h1", "h2"))
  author <- first_text(node, c(".docAuthors", ".rdp__docAuthors", ".sm-margin-bottomNews"))

  body <- html_element(node, ".docOcurrContainer, .DocText, .rdp__DocText")
  if (inherits(body, "xml_missing")) body <- node
  paras <- html_text2(html_elements(body, "p"))
  if (!length(paras)) paras <- str_split(html_text2(body), "\n+")[[1]]
  paras <- str_squish(paras)
  cut <- which(str_detect(asciify(paras), teaser_marker))
  if (length(cut)) paras <- paras[seq_len(cut[1] - 1)]
  paras <- paras[nzchar(paras) & !str_detect(asciify(paras), boilerplate) &
                 str_count(paras, "\\S+") >= min_paragraph_words]
  if (!is.na(title)) paras <- paras[paras != title]

  tibble(
    source_file = basename(file), file_index = idx,
    europresse_id = docid, media_raw = media, header = header,
    title = title, author = author,
    paragraphs = list(paras)
  )
}

read_europresse_html <- function(file) {
  doc  <- read_html(file, encoding = "UTF-8")
  arts <- html_elements(doc, "article")
  if (!length(arts)) arts <- list(html_element(doc, "body"))
  map2_dfr(seq_along(arts), arts, ~ parse_article_node(.y, file, .x))
}

# =============================================================================
# 3. Corpus construction
# =============================================================================
build_corpus <- function(input_dir) {
  files <- list.files(input_dir, pattern = "\\.(html?|HTML?)$", full.names = TRUE, recursive = TRUE)
  if (!length(files)) stop("No .html file found in ", input_dir,
                           " (export from Europresse in HTML format).")
  raw <- map_dfr(files, read_europresse_html)

  arts <- raw |>
    mutate(
      media   = normalise_media(media_raw),
      edition = if_else(str_detect(tolower(coalesce(media_raw, "")), "site web|\\.fr|web"),
                        "web", "print"),
      date    = as.Date(map2_dbl(header, europresse_id, ~ as.numeric(parse_fr_date(.x, .y))),
                        origin = "1970-01-01"),
      text    = map_chr(paragraphs, ~ paste(.x, collapse = "\n\n")),
      n_words = str_count(text, "\\S+")
    )

  # --- convention attribution (on title + text) -----------------------------
  norm_full <- tolower(asciify(paste(coalesce(arts$title, ""), arts$text)))
  for (cv in names(convention_patterns)) {
    arts[[paste0("mentions_", cv)]] <- str_count(norm_full, regex(convention_patterns[[cv]], ignore_case = TRUE))
  }
  mcols <- paste0("mentions_", names(convention_patterns))
  mm <- as.matrix(arts[, mcols])
  arts$n_conventions_named <- rowSums(mm >= 1)
  # main convention = most mentioned; ties broken by the most recent convention
  # already launched at the article's date
  pick_main <- function(r, d) {
    if (max(r) == 0) return(NA_character_)
    tied <- names(convention_patterns)[r == max(r)]
    if (length(tied) == 1 || is.na(d)) return(tied[1])
    ok <- tied[convention_launch[tied] <= d]
    if (!length(ok)) return(tied[1])
    ok[which.max(convention_launch[ok])]
  }
  arts$convention_text <- map_chr(seq_len(nrow(mm)), ~ pick_main(mm[.x, ], arts$date[.x]))
  arts$convention_file <- NA_character_
  if (!is.null(params$file_convention)) {
    stem <- toupper(tools::file_path_sans_ext(arts$source_file))
    for (k in names(params$file_convention))
      arts$convention_file[str_detect(stem, paste0(toupper(k), "$"))] <- params$file_convention[[k]]
  }
  arts$convention_main <- coalesce(arts$convention_file, arts$convention_text)
  arts$attribution_disagrees <- !is.na(arts$convention_file) & !is.na(arts$convention_text) &
                                arts$convention_file != arts$convention_text
  arts$convention_tie  <- apply(mm, 1, function(r) sum(r == max(r)) > 1 & max(r) > 0)

  # --- deduplication --------------------------------------------------------
  arts <- arts |>
    mutate(.key_title  = str_to_lower(asciify(coalesce(title, ""))),
           .key_prefix = str_sub(str_to_lower(asciify(text)), 1, params$dedup_prefix_chars)) |>
    arrange(date, edition != "print")          # keep the print version first
  dup <- duplicated(arts[, c("media", ".key_title", "date")]) |
         (duplicated(arts[, c("media", ".key_prefix")]) & nchar(arts$.key_prefix) > 50)
  removed <- arts[dup, ]
  arts <- arts[!dup, ] |> select(-starts_with(".key"))

  arts <- arts |>
    mutate(doc_id = sprintf("%s_%s_%04d",
                            recode(media, "Le Monde" = "LM", "Le Figaro" = "LF",
                                   "Aujourd'hui en France" = "AEF", .default = "OTH"),
                            format(date, "%Y%m%d"), row_number())) |>
    relocate(doc_id)

  list(articles = arts, removed = removed)
}

# =============================================================================
# 4. Coding
# =============================================================================
make_segments <- function(arts) {
  arts |>
    select(doc_id, paragraphs) |>
    mutate(paragraphs = map(paragraphs, ~ tibble(para_id = seq_along(.x), text = .x))) |>
    unnest(paragraphs) |>
    mutate(seg_uid = paste0(doc_id, "_p", para_id))
}

mask_text <- function(x) {
  for (cv in names(convention_patterns))
    x <- str_replace_all(x, regex(convention_patterns[[cv]], ignore_case = TRUE), paste0(" CONVREF", cv, " "))
  for (p in mask_patterns)
    x <- str_replace_all(x, regex(p, ignore_case = TRUE), " CONVREF ")
  x
}

# Rule: paragraph naming a convention other than the article's main one
cross_reference_hits <- function(segs, norm, arts, codebook) {
  main <- arts$convention_main[match(segs$doc_id, arts$doc_id)]
  row <- codebook[codebook$code == "Rappel d'exp\u00e9riences prec\u00e9dentes", ]
  if (!nrow(row)) return(NULL)
  out <- map_dfr(names(convention_patterns), function(cv) {
    w <- which(str_detect(norm, paste0("CONVREF", cv, "\\b")) & !is.na(main) & main != cv)
    if (!length(w)) return(NULL)
    tibble(seg_uid = segs$seg_uid[w], category = row$category, parent = row$parent,
           code = row$code, n_hits = 1L, matched = paste0("[reference to ", cv, "]"))
  })
  out
}

code_segments <- function(segs, codebook, arts) {
  norm <- mask_text(asciify(segs$text))
  cb <- filter(codebook, auto, !is.na(pattern))
  hits <- map_dfr(seq_len(nrow(cb)), function(i) {
    pat <- paste0("(?<![A-Za-z])(?:", cb$pattern[i], ")")
    m <- str_extract_all(norm, regex(pat, ignore_case = !cb$case_sensitive[i]))
    n <- lengths(m); w <- which(n > 0)
    if (!length(w)) return(NULL)
    tibble(seg_uid = segs$seg_uid[w], category = cb$category[i], parent = cb$parent[i],
           code = cb$code[i], n_hits = n[w],
           matched = map_chr(m[w], ~ paste(unique(tolower(.x)), collapse = " | ")))
  })
  hits <- bind_rows(hits, cross_reference_hits(segs, norm, arts, codebook)) |>
    group_by(seg_uid, category, parent, code) |>
    summarise(n_hits = sum(n_hits), matched = paste(unique(matched), collapse = " | "), .groups = "drop")
  if (!nrow(hits)) return(hits)
  # co-occurrence rules
  req <- filter(cb, !is.na(requires)) |> select(code, requires)
  if (nrow(req)) {
    present <- distinct(hits, seg_uid, code)
    hits <- hits |>
      left_join(req, by = "code") |>
      left_join(mutate(present, ok = TRUE), by = c("seg_uid", "requires" = "code")) |>
      filter(is.na(requires) | !is.na(ok)) |>
      select(-requires, -ok)
  }
  hits
}

# =============================================================================
# 5. Aggregation
# =============================================================================
aggregate_coding <- function(arts, segs, hits, codebook) {
  hits_doc <- hits |> left_join(select(segs, seg_uid, doc_id, para_id), by = "seg_uid")

  code_mat <- hits_doc |>
    count(doc_id, code, name = "n_paragraphs") |>
    pivot_wider(names_from = code, values_from = n_paragraphs, values_fill = 0)
  code_mat <- left_join(select(arts, doc_id), code_mat, by = "doc_id") |>
    mutate(across(-doc_id, ~ coalesce(.x, 0L)))

  cat_long <- hits_doc |> distinct(doc_id, category)
  cat_mat <- cat_long |> mutate(v = 1L) |>
    pivot_wider(names_from = category, values_from = v, values_fill = 0L)
  cat_mat <- left_join(select(arts, doc_id), cat_mat, by = "doc_id") |>
    mutate(across(-doc_id, ~ coalesce(.x, 0L)))

  meta <- select(arts, doc_id, media, convention_main, n_words)
  denom <- count(meta, media, convention_main, name = "n_articles")
  words <- meta |> group_by(media, convention_main) |> summarise(words = sum(n_words), .groups = "drop") |>
    left_join(segs |> left_join(meta, by = "doc_id") |> count(media, convention_main, name = "n_paragraphs"),
              by = c("media", "convention_main"))

  summary <- hits_doc |>
    left_join(meta, by = "doc_id") |>
    group_by(media, convention_main, category) |>
    summarise(n_articles_with_category = n_distinct(doc_id),
              n_coded_paragraphs = n_distinct(seg_uid), .groups = "drop") |>
    complete(nesting(media, convention_main), category = unique(codebook$category),
             fill = list(n_articles_with_category = 0L, n_coded_paragraphs = 0L)) |>
    left_join(denom, by = c("media", "convention_main")) |>
    left_join(words, by = c("media", "convention_main")) |>
    mutate(share_articles = round(n_articles_with_category / n_articles, 3),
           share_paragraphs = round(n_coded_paragraphs / n_paragraphs, 3),
           paragraphs_per_1000_words = round(1000 * n_coded_paragraphs / words, 2)) |>
    arrange(convention_main, media, category)

  list(code_mat = code_mat, cat_mat = cat_mat, summary = summary, hits_doc = hits_doc)
}

write_taguette_files <- function(arts, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  pwalk(list(arts$doc_id, arts$media, arts$date, arts$title, arts$paragraphs),
        function(id, me, da, ti, pa) {
          txt <- c(paste0("ID: ", id), paste0("Media: ", me), paste0("Date: ", da),
                   paste0("Titre: ", ti), "",
                   paste0("[§", seq_along(pa), "] ", pa))
          write_lines(txt, file.path(dir, paste0(id, ".txt")))
        })
}

# =============================================================================
# 6. Run
# =============================================================================
run_pipeline <- function(input_dir, output_dir) {
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  corp <- build_corpus(input_dir)
  all_arts <- corp$articles |>
    mutate(in_design_outlets = if (is.null(params$design_outlets)) TRUE else media %in% params$design_outlets,
           names_convention = (mentions_C3 + mentions_ELC + mentions_CTC) >= params$min_convention_mentions)
  write_csv(select(all_arts, -paragraphs, -text), file.path(output_dir, "articles_all.csv"))
  arts <- all_arts |>
    filter(in_design_outlets, !is.na(convention_main),
           !is.na(convention_file) | names_convention,
           edition %in% params$editions)
  off_topic <- sum(!all_arts$names_convention & is.na(all_arts$convention_file))
  outside <- sum(!all_arts$in_design_outlets)
  other_edition <- sum(all_arts$in_design_outlets & !all_arts$edition %in% params$editions)

  segs <- make_segments(arts)
  hits <- code_segments(segs, codebook, arts)
  hits <- filter(hits, !str_starts(code, "_"))          # auxiliary codes are not reported
  agg  <- aggregate_coding(arts, segs, hits, filter(codebook, !str_starts(code, "_")))

  coded <- agg$hits_doc |>
    left_join(select(segs, seg_uid, text), by = "seg_uid") |>
    mutate(extract = str_trunc(text, params$extract_chars)) |>
    select(doc_id, para_id, category, parent, code, n_hits, matched, extract)

  write_csv(select(arts, -paragraphs, -text), file.path(output_dir, "articles.csv"))
  write_csv(select(segs, doc_id, para_id, text), file.path(output_dir, "segments.csv"))
  write_csv(coded, file.path(output_dir, "coded_segments.csv"))
  write_csv(agg$code_mat, file.path(output_dir, "article_code_matrix.csv"))
  write_csv(agg$cat_mat, file.path(output_dir, "article_category_matrix.csv"))
  write_csv(agg$summary, file.path(output_dir, "summary_by_media_convention.csv"))
  write_csv(select(corp$removed, source_file, media, date, title),
            file.path(output_dir, "duplicates_removed.csv"))
  write_taguette_files(arts, file.path(output_dir, "taguette_import"))

  message(sprintf("Design-outlet articles dropped because of their edition (params$editions): %d", other_edition))
  message(sprintf(paste0("Articles parsed: %d | duplicates removed: %d | outside design outlets: %d | ",
                         "unattributed (no file match, no convention named): %d | kept: %d | paragraphs: %d | ",
                         "coded paragraph-code pairs: %d"),
                  nrow(corp$articles) + nrow(corp$removed), nrow(corp$removed), outside,
                  off_topic, nrow(arts), nrow(segs), nrow(coded)))
  print(count(arts, convention_main, media, edition))
  message("Codes NOT coded automatically (manual / assisted coding needed): ",
          paste(codebook$code[!codebook$auto], collapse = "; "))
  invisible(list(articles = arts, segments = segs, coded = coded, summary = agg$summary))
}

# Set NO_RUN <- TRUE before source() to load the functions without running.
if (!exists("NO_RUN") || !isTRUE(NO_RUN)) {
  res <- run_pipeline(input_dir, output_dir)
}
