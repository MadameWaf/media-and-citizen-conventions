# Media coverage of French citizens' assemblies: R workflow

Run every script with this folder as the working directory (RStudio: Session > Set Working Directory > To Source File Location).

| Order | Script | What it does |
|---|---|---|
| 1 | `ca_media_methods.R` | Corpus 1: open coding (Taguette) → attributes, final codebook shares, human/Claude agreement |
| 1b | `corpus1_01_clean_database.R` | Corpus 1: Europresse HTML (in `data/europresse_corpus1/`) → cleaned database and a blank manual coding sheet |
| 2 | `corpus2_01_clean_database.R` | Corpus 2: Europresse HTML → cleaned database of articles and paragraphs, with a cleaning log |
| 3 | `corpus2_02_systematic_coding.R` | Corpus 2: coding sheets, stratified blind reliability sample, checks, reliability (kappa, AC1, Krippendorff's alpha with bootstrap CI), reconciliation, analysis tables |

## Before running Corpus 2

Put your Europresse HTML exports in `data/europresse/`. Each file name must end with the convention: `...CCC.HTML` (C3), `...EFCC.HTML` (ELC), `...CTCC.HTML` (CTC). The exports are not included here.

## The coding round (script 3)

1. **First run.** The script writes `data/corpus2/coding/coding_sheet_main` (every paragraph to code) and `coding_sheet_blind_round1` (the reliability sample). Each sheet comes as .csv, and as .xlsx if `writexl` is installed.
2. **Coding.** The main coder fills the main sheet. The second coder fills the blind sheet without seeing the main coding. In the sheet, put 1 in a code column when the code applies; valence is `+`, `-`, `+/-` or blank.
3. **Second run.** Save the completed sheets as `coderA_claude.csv` (or change `coder_A_file`) and `coderB_round1.csv`, then run again. You get the checks (C), reliability (D) and a disagreements file (E).
4. **Reconciliation.** Fill `reconciled_codes`, `reconciled_valence` and `rule_applied` in `disagreements_roundN.csv` and save it as `reconciled_roundN.csv`. The third run applies it to the master coding and writes the tables (F).
5. **New round.** If a code is unreliable (alpha < .667), revise its rule in the codebook and set `round_id <- 2`. That draws a new sample from the remaining articles; recode it and repeat.

The main coding included (`coderA_claude.csv`) is Claude's coding of the 3,001 paragraphs. Without a second coding, the script skips reliability and reconciliation and writes the tables from the main coding alone.
