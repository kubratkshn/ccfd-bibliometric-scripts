# Three Decades of Machine Learning in Credit Card Fraud Detection: R scripts

R code behind the bibliometric analysis (Scopus + Web of Science, 1993–2025, English, articles and conference papers).

The database exports cannot be shared because of licence terms. With your own licensed account, repeat the searches (strings and dates are in the supplement) and run the scripts in the order below.

## Order of the scripts

| Step | File | Purpose |
|---|---|---|
| 01 | `01_korpus_kurulum_v4.R` | Merge Scopus and WoS exports, remove duplicates (K3a, K3b), retracted records (K1), lexical scope rule (K4a); write the screening sheets for K4b and K4c |
| 02 | `02_manuel_tarama_uygula_v3.R` | Apply the manual scope decisions (K4b, K4c); write the final corpus and the screening report |
| 03 | `03_etiketleme_v2.R` | Label ML / non-ML and algorithm families |
| 03b | `03b_k4_duyarlilik.R` | Sensitivity of the ML share to records without a field term in the title |
| 04 | `04_ileri_analizler.R` | RPYS and further analyses |
| 05 | `05_cocitation.R` | Reference normalisation and co-citation network |
| 06 | `06_bibcoupling.R` | Bibliographic coupling network |
| 07 | `07_tablolar.R` | Tables: authors, journals (SJR 2024), countries, institutions |
| 08 | `08_anahtar_kelime.R` | Keyword layer: network, rising keywords, thematic map |
| 09 | `09_donem_duyarlilik.R` | Period-boundary sensitivity check |
| 10 | `10_kunye_listesi.R` | Reference details taken from the corpus |
| 11 | `11_doi_kontrol.R` | DOI check of the reference list through Crossref |
| 12 | `12_vosviewer_biblioshiny.R` | Files for VOSviewer and Biblioshiny |
| 13 | `13_sekil2_yillik.R` | Figure 2: records per year, 1993–2025 |
| 14 | `14_dogrulama_ornek.R` | Label validation, step 1: draws a simple random sample of 200 records and writes a blind coding form (no automatic labels) and a separate key |
| 14b | `14b_dogrulama_hesap.R` | Label validation, step 2: precision, recall (95% Wilson intervals) and Cohen's kappa of the automatic labels against the hand codes |

## Scope screening (K4)

K4 has three parts. All decisions are made by the authors and are saved in `outputs/EK_K4_kararlari.csv`.

* **K4a** – lexical rule on title and abstract (detection-related terms). Automatic.
* **K4b** – every record excluded by K4a is read; records that present a detection method are reinstated.
* **K4c** – the most-cited records that passed K4a are read against one criterion (card fraud is the main problem or the main empirical case of the paper); records that fail it are removed. The same criterion is applied to a random sample of records whose title has no field term; their share is reported but they are not removed, because that part of the corpus is not read in full.

Steps 01 and 02 write the screening sheets (`outputs/K4_elenen_TARA.csv`, `outputs/K4c_ust_atif_TARA.csv`, `outputs/K4c_kuyruk_TARA.csv`). Fill the `karar` column (`IN` or `OUT`) and run step 02. Step 01 never overwrites a sheet that already holds decisions. After step 02 run steps 03 and later again.

## Label validation (steps 14 and 14b)

The term lists of step 03 were checked against hand coding. Step 14 draws 200 records at random (seed 20261211) from the labelled corpus and writes `dogrulama_kodlama_formu.csv` (title, abstract, keywords; empty columns `ML`, `Ensemble`, `Deep_learning`) and `dogrulama_anahtar.csv` (automatic labels, not to be opened before coding). The coder fills the form with 1 or 0 from the title, abstract and author keywords, without seeing the automatic labels. Step 14b then computes precision, recall and kappa; a filled `.xlsx` form is read as well as a `.csv`.

## Software

R 4.5.3, bibliometrix 5.2.1, igraph 2.2.2, dplyr 1.2.0, readr 2.2.0, VOSviewer 1.6.20.
Random seed for samples, network layouts and clustering: 2026 (the validation sample of step 14 uses 20261211). Packages used by steps 14 and 14b: readr, readxl.

Step 11 sends a contact address to Crossref's polite pool. Set it in your own environment (`Sys.setenv(CROSSREF_MAILTO = "you@example.org")`) before running; no address is stored in the code.

## Extra input

`scimagojr_2024.csv` (SCImago Journal Rank, 2024 edition) from https://www.scimagojr.com/journalrank.php is needed by step 07 for journal quartiles.

## Licence

Code: MIT.
