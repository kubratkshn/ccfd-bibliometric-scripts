# =============================================================================
#  11 — KAYNAKÇA DOI KONTROLÜ  (Hakem 2: atıf ve kaynakça denetimi)
#
#  Amaç: Kaynakçadaki her DOI'yi Crossref'ten sorgulayıp başlık, dergi, cilt,
#        sayfa ve yazarları kayıtla karşılaştırmak. Uyuşmazlık = elle düzelt.
#  GİRDİ : internet (Crossref, ücretsiz)       ÇIKTI: outputs/doi_kontrol.csv / .txt
#  ÇALIŞTIRMA: source("11_doi_kontrol.R")      Sonra doi_kontrol.txt'i bana at.
# =============================================================================
for (p in "jsonlite") if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
dir.create("outputs", showWarnings = FALSE)

# Kaynakçadaki girişler: "Kısa ad | makale yılı | DOI"
REF <- c(
  "Alarfaj 2022|2022|10.1109/ACCESS.2022.3166891",
  "Aleskerov 1997|1997|10.1109/CIFER.1997.618940",
  "Aria 2017|2017|10.1016/j.joi.2017.08.007",
  "Awoyemi 2017|2017|10.1109/ICCNI.2017.8123782",
  "Benjamini 1995|1995|10.1111/j.2517-6161.1995.tb02031.x",
  "Bhattacharyya 2011|2011|10.1016/j.dss.2010.08.008",
  "Blondel 2008|2008|10.1088/1742-5468/2008/10/P10008",
  "Bolton 2002|2002|10.1214/ss/1042727940",
  "Btoush 2023|2023|10.7717/peerj-cs.1278",
  "Carcillo 2021|2021|10.1016/j.ins.2019.05.042",
  "Chaquet-Ulldemolins 2022|2022|10.3390/app12083856",
  "Chawla 2002|2002|10.1613/jair.953",
  "Cobo 2011|2011|10.1016/j.joi.2010.10.002",
  "Cohen 1960|1960|10.1177/001316446002000104",
  "Correa Bahnsen 2016|2016|10.1016/j.eswa.2015.12.030",
  "Dal Pozzolo 2018|2018|10.1109/TNNLS.2017.2736643",
  "Dal Pozzolo 2015|2015|10.1109/SSCI.2015.33",
  "Donthu 2021|2021|10.1016/j.jbusres.2021.04.070",
  "Dornadula 2019|2019|10.1016/j.procs.2020.01.057",
  "Dorronsoro 1997|1997|10.1109/72.595879",
  "Esenogho 2022|2022|10.1109/ACCESS.2022.3148298",
  "Falagas 2008|2008|10.1096/fj.07-9492LSF",
  "Fiore 2019|2019|10.1016/j.ins.2017.12.030",
  "Ghosh 1994|1994|10.1109/HICSS.1994.323314",
  "Gouda 2025|2025|10.1109/ICCA66035.2025.11430904",
  "Han 2022|2022|10.1109/TSMC.2022.3171549",
  "Hernandez Aros 2024|2024|10.1057/s41599-024-03606-0",
  "Hochreiter 1997|1997|10.1162/neco.1997.9.8.1735",
  "Hove 2024|2024|10.5530/jscires.13.1.4",
  "Ileberi 2022|2022|10.1186/s40537-022-00573-8",
  "Jurgovsky 2018|2018|10.1016/j.eswa.2018.01.037",
  "Mahya 2023|2023|10.22219/jrak.v13i3.28487",
  "Mansour 2022|2022|10.1108/JFC-03-2021-0052",
  "Muria 2023|2023|10.47353/ijema.v1i5.69",
  "Ngai 2011|2011|10.1016/j.dss.2010.08.006",
  "Page 2021|2021|10.1136/bmj.n71",
  "Quah 2008|2008|10.1016/j.eswa.2007.08.093",
  "Randhawa 2018|2018|10.1109/ACCESS.2018.2806420",
  "Salekshahrezaee 2023|2023|10.1186/s40537-023-00684-w",
  "Srivastava 2008|2008|10.1109/TDSC.2007.70228",
  "Taha 2020|2020|10.1109/ACCESS.2020.2971354",
  "Thakkar 2025|2025|10.56042/alis.v72i2.14752",
  "Van Eck 2009|2009|10.1002/asi.21075",
  "Van Eck 2010|2010|10.1007/s11192-009-0146-3",
  "Wang 2024|2024|10.1186/s40537-024-00905-w",
  "Wilson 1927|1927|10.1080/01621459.1927.10502953",
  "Zhu 2020|2020|10.1016/j.neucom.2020.04.078"
)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
tek <- function(x) {                       # her alani TEK bir metne cevir (bos ise "")
  x <- unlist(x, use.names = FALSE)
  if (length(x) == 0) "" else paste(as.character(x), collapse = " ")
}

oku <- function(doi) {
  u <- paste0("https://api.crossref.org/works/", utils::URLencode(doi, reserved = TRUE),
              "?mailto=", Sys.getenv("CROSSREF_MAILTO", ""))
  r <- tryCatch(jsonlite::fromJSON(u, simplifyVector = FALSE)$message, error = function(e) NULL)
  if (is.null(r)) return(data.frame(doi = doi, durum = "BULUNAMADI/HATA", stringsAsFactors = FALSE))
  tryCatch({
    yaz <- vapply(r[["author"]] %||% list(), function(a)
      paste0(tek(a[["family"]]), ", ", substr(tek(a[["given"]]), 1, 1)), character(1))
    yil <- NA_integer_
    for (k in c("published-print", "published-online", "issued")) {
      y <- suppressWarnings(as.integer(unlist(r[[k]][["date-parts"]])[1]))
      if (length(y) == 1 && !is.na(y)) { yil <- y; break }
    }
    sayfa <- tek(r[["page"]]); if (sayfa == "") sayfa <- tek(r[["article-number"]])
    data.frame(doi = doi, durum = "ok", yil = yil,
               baslik = substr(tek(r[["title"]]), 1, 110),
               dergi = substr(tek(r[["container-title"]]), 1, 70),
               cilt = tek(r[["volume"]]), sayi = tek(r[["issue"]]), sayfa = sayfa,
               yazarlar = paste(head(yaz, 4), collapse = "; "),
               n_yazar = length(yaz), stringsAsFactors = FALSE)
  }, error = function(e)
    data.frame(doi = doi, durum = paste("AYRISTIRMA HATASI:", conditionMessage(e)),
               stringsAsFactors = FALSE))
}


out <- list()
for (s in REF) {
  p <- strsplit(s, "\\|")[[1]]
  cat("Sorgulanıyor:", p[1], "\n")
  d <- oku(p[3]); d$kisa <- p[1]; d$yil_makale <- as.integer(p[2]); out[[length(out) + 1]] <- d
  Sys.sleep(0.6)
}
cols <- c("kisa","doi","durum","yil_makale","yil","baslik","dergi","cilt","sayi","sayfa","yazarlar","n_yazar")
out <- do.call(rbind, lapply(out, function(d) { for (k in setdiff(cols, names(d))) d[[k]] <- NA; d[, cols] }))
out$yil_fark <- ifelse(!is.na(out$yil) & out$yil != out$yil_makale, "YIL?", "")
write.csv(out, "outputs/doi_kontrol.csv", row.names = FALSE, fileEncoding = "UTF-8")
sink("outputs/doi_kontrol.txt", split = FALSE)
for (i in seq_len(nrow(out))) {
  o <- out[i, ]
  cat(sprintf("%s | %s | %s | makale yili %s, Crossref yili %s %s\n   %s\n   %s | cilt %s | sayı %s | sayfa %s\n   %s (n=%s)\n",
              o$kisa, o$doi, o$durum, o$yil_makale, o$yil, o$yil_fark, o$baslik, o$dergi, o$cilt, o$sayi, o$sayfa, o$yazarlar, o$n_yazar))
}
sink()
cat("\nTamam. outputs/doi_kontrol.txt dosyasını bana at.\n")
