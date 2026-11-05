# Üç veride son 28 günün tahmin hataları: PSF 0.5, psfplus (takvimsiz ve takvimli), naive tahmin
# ve Türkiye verisi için EPİAŞ Yük Tahmin Planı
# Paket klasöründe çalıştırılır: source("karsilastirma/sonuclar.R")
# Çıktılar (karsilastirma/ klasöründe):
#   sonuclar.csv             her veri ve yöntem için RMSE, MAPE ve kapsama oranı
#   psf05_calistirmalar.csv  PSF 0.5'in her çalıştırmasında seçilen K, W ve hatalar
#   gunluk_hatalar.csv       her test gününün hataları
#   sonuclar.md              özet tablo
# Makaledeki Sonuçlar bölümü bu CSV dosyalarından okunur.
#
# Yöntem evaluate() ile aynı. Her veride son 28 gün test için ayrılır. K ve W test öncesindeki günlerle
# seçilir, sonra her test günü kendisinden önceki bütün günlerle tahmin edilir.
# PSF 0.5 k-means'i tek başlangıçla çalıştırdığı için sonucu her çalıştırmada değişebiliyor. Bu yüzden
# PSF 0.5 on kez çalıştırılır ve tabloya ortalaması yazılır. psfplus her çalıştırmada aynı sonucu verir.
# Script yaklaşık 15 dakika sürer. En uzun kısım PSF 0.5'in Türkiye verisindeki çalıştırmaları.

if (!requireNamespace("PSF", quietly = TRUE)) install.packages("PSF")
pkgload::load_all(".", quiet = TRUE)

test_gun <- 28      # test edilen son gün sayısı
naive_lag <- 7      # naive tahmin geçen haftanın aynı günü
psf05_tekrar <- 10  # PSF 0.5'in kaç kez çalıştırılacağı

epias <- readRDS("data-raw/temiz/epias_yuk.rds")
vic <- readRDS("data-raw/temiz/vic_elec_yuk.rds")
taylor <- readRDS("data-raw/temiz/taylor_yuk.rds")

# taylor'ın kapsadığı 5 Haziran ile 27 Ağustos 2000 arasında İngiltere ve Galler'de resmî tatil yok.
veriler <- list(
  list(ad = "Türkiye", veri = epias, cycle = 24, tatil = tr_holidays$date),
  list(ad = "Victoria", veri = vic, cycle = 48, tatil = unique(vic$tarih[vic$tatil])),
  list(ad = "İngiltere ve Galler", veri = taylor, cycle = 48, tatil = NULL))

# PSF 0.5 ile evaluate() ile aynı değerlendirme. K ve W, PSF 0.5'in kendi yöntemiyle eğitim günlerinden
# seçilir. Her test günü için PSF 0.5 o güne kadarki bütün günlerle ve bu K ve W ile yeniden kurulur,
# sonra ertesi gün tahmin edilir. 'gunler' her satırı bir gün olan matris.
psf05_degerlendir <- function(gunler, test_gun) {
  cycle <- ncol(gunler)
  n_egitim <- nrow(gunler) - test_gun
  seri <- function(n) as.vector(t(gunler[1:n, ]))
  model <- suppressWarnings(PSF::psf(seri(n_egitim), cycle = cycle))
  tahmin <- matrix(NA_real_, test_gun, cycle)
  for (i in seq_len(test_gun)) {
    m <- PSF::psf(seri(n_egitim + i - 1), k = model$k, w = model$w, cycle = cycle)
    tahmin[i, ] <- suppressWarnings(PSF:::predict.psf(m, n.ahead = cycle))
  }
  list(k = model$k, w = model$w, tahmin = tahmin)
}

cat("Çalıştırma tarihi:", format(Sys.time(), "%d.%m.%Y %H:%M"), "\n")
cat("PSF sürümü:", as.character(packageVersion("PSF")), " | psfplus sürümü:",
    as.character(packageVersion("psfplus")), "\n")

sonuclar <- NULL
calistirmalar <- NULL
gunluk <- NULL
donemler <- NULL
for (v in veriler) {
  cat("\n", v$ad, "\n", sep = "")
  gunler <- matrix(v$veri$yuk, ncol = v$cycle, byrow = TRUE)
  test <- nrow(gunler) - test_gun + seq_len(test_gun)
  gercek <- gunler[test, ]
  tarihler <- unique(v$veri$tarih)
  donemler <- rbind(donemler, data.frame(veri = v$ad, ilk = min(tarihler[test]), son = max(tarihler[test]),
                                         egitim = min(test) - 1, tatil = sum(tarihler[test] %in% v$tatil)))

  # PSF 0.5, on çalıştırma
  psf05 <- lapply(seq_len(psf05_tekrar), function(i) {
    sure <- system.time(r <- psf05_degerlendir(gunler, test_gun))[["elapsed"]]
    c(r, sure = sure)
  })
  # rmse() ve mape(), evaluate() fonksiyonunun kullandığı hata ölçüleri
  bilgi <- function(ad) sapply(psf05, function(r) r[[ad]])
  calistirmalar <- rbind(calistirmalar, data.frame(
    veri = v$ad, calistirma = seq_len(psf05_tekrar), k = bilgi("k"), w = bilgi("w"),
    RMSE = sapply(psf05, function(r) rmse(gercek, r$tahmin)),
    MAPE = sapply(psf05, function(r) mape(gercek, r$tahmin)), sure_sn = bilgi("sure")))
  son05 <- calistirmalar[calistirmalar$veri == v$ad, ]
  hepsi <- function(x) paste(sort(unique(x)), collapse = " ")

  # psfplus, takvimsiz ve takvimli
  sure1 <- system.time(ev1 <- evaluate(v$veri$yuk, cycle = v$cycle, test_days = test_gun,
                                       naive_lag = naive_lag))[["elapsed"]]
  sure2 <- system.time(ev2 <- evaluate(v$veri$yuk, cycle = v$cycle, test_days = test_gun,
                                       naive_lag = naive_lag, dates = v$veri$tarih,
                                       holidays = v$tatil))[["elapsed"]]
  stopifnot(isTRUE(all.equal(ev1$actual, gercek)), isTRUE(all.equal(ev2$actual, gercek)))
  plan <- NULL
  if (!is.null(v$veri$yuk_tahmin_plani))
    plan <- matrix(v$veri$yuk_tahmin_plani, ncol = v$cycle, byrow = TRUE)[test, ]

  # Bütün test günlerinin hataları
  satir <- function(yontem, tahmin, ev = NULL, k = NA, w = NA, sure = NA) {
    kapsama <- function(L) if (is.null(ev)) NA else ev$coverage$coverage[ev$coverage$level == L]
    data.frame(veri = v$ad, yontem = yontem, RMSE = rmse(gercek, tahmin), MAPE = mape(gercek, tahmin),
               kapsama_80 = kapsama(80), kapsama_95 = kapsama(95),
               k = as.character(k), w = as.character(w), sure_sn = sure)
  }
  yeni <- rbind(
    data.frame(veri = v$ad, yontem = "PSF 0.5", RMSE = mean(son05$RMSE), MAPE = mean(son05$MAPE),
               kapsama_80 = NA, kapsama_95 = NA, k = hepsi(son05$k), w = hepsi(son05$w),
               sure_sn = mean(son05$sure_sn)),
    satir("psfplus takvimsiz", ev1$forecast, ev1, ev1$k, ev1$w, sure1),
    satir("psfplus takvimli", ev2$forecast, ev2, ev2$k, ev2$w, sure2),
    satir("Naive", ev1$naive))
  if (!is.null(plan)) yeni <- rbind(yeni, satir("EPİAŞ planı", plan))
  print(yeni, row.names = FALSE, digits = 4)
  sonuclar <- rbind(sonuclar, yeni)

  # Her test gününün hataları. sapma, tahminin gerçek değerden ortalama farkı (artı ise yüksek tahmin).
  # PSF 0.5 için on çalıştırmanın ortalaması. komsu, psfplus'ın ortalamasını aldığı komşu gün sayısı.
  hata <- function(tahmin) data.frame(RMSE = row_rmse(gercek, tahmin), MAPE = row_mape(gercek, tahmin),
                                      sapma = rowMeans(tahmin - gercek))
  gunluk_satir <- function(yontem, hatalar, ev = NULL) {
    icinde <- function(L) if (is.null(ev)) NA else
      rowMeans(gercek >= ev$lower[[as.character(L)]] & gercek <= ev$upper[[as.character(L)]]) * 100
    data.frame(veri = v$ad, tarih = tarihler[test], gun_tipi = as.character(day_type(tarihler[test], v$tatil)),
               yontem = yontem, gercek = rowMeans(gercek), hatalar,
               komsu = if (is.null(ev)) NA else ev$by_cycle$neighbors,
               kapsama_80 = icinde(80), kapsama_95 = icinde(95))
  }
  gunluk <- rbind(gunluk,
                  gunluk_satir("PSF 0.5", Reduce(`+`, lapply(psf05, function(r) hata(r$tahmin))) / psf05_tekrar),
                  gunluk_satir("psfplus takvimsiz", hata(ev1$forecast), ev1),
                  gunluk_satir("psfplus takvimli", hata(ev2$forecast), ev2),
                  gunluk_satir("Naive", hata(ev1$naive)))
  if (!is.null(plan)) gunluk <- rbind(gunluk, gunluk_satir("EPİAŞ planı", hata(plan)))
}

# CSV dosyaları (sayılar virgülden sonra 6 basamağa yuvarlanır)
yuvarla <- function(d) {
  sayi <- vapply(d, is.numeric, logical(1))
  d[sayi] <- lapply(d[sayi], round, 6)
  d
}
write.csv(yuvarla(sonuclar), "karsilastirma/sonuclar.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(yuvarla(calistirmalar), "karsilastirma/psf05_calistirmalar.csv", row.names = FALSE,
          fileEncoding = "UTF-8")
write.csv(yuvarla(gunluk), "karsilastirma/gunluk_hatalar.csv", row.names = FALSE, fileEncoding = "UTF-8")

# Markdown özeti
virgul <- function(x, d) ifelse(is.na(x), "", formatC(round(x, d), format = "f", digits = d, big.mark = ".",
                                                      decimal.mark = ","))
tarih <- function(x) format(x, "%d.%m.%Y")
tablo <- sprintf("| %s | %s | %s | %s | %s | %s | %s | %s |", sonuclar$veri, sonuclar$yontem,
                 virgul(sonuclar$RMSE, 0), virgul(sonuclar$MAPE, 2), virgul(sonuclar$kapsama_80, 1),
                 virgul(sonuclar$kapsama_95, 1), ifelse(is.na(sonuclar$k), "", sonuclar$k),
                 ifelse(is.na(sonuclar$w), "", sonuclar$w))
aralik <- vapply(split(calistirmalar, factor(calistirmalar$veri, levels = unique(calistirmalar$veri))),
                 function(d) sprintf("- %s: MAPE %s ile %s arasında, RMSE %s ile %s arasında.", d$veri[1],
                                     virgul(min(d$MAPE), 2), virgul(max(d$MAPE), 2),
                                     virgul(min(d$RMSE), 0), virgul(max(d$RMSE), 0)), character(1))
writeLines(c("# Üç veride son 28 günün tahmin hataları", "",
             paste0("Bu dosya `karsilastirma/sonuclar.R` ile üretildi (", format(Sys.Date(), "%d.%m.%Y"), ")."),
             "",
             "Her veride son 28 gün test edildi. K ve W test öncesindeki günlerle seçildi, her test günü kendisinden önceki bütün günlerle tahmin edildi. Naive tahmin geçen haftanın aynı günü. RMSE verinin biriminde (MW), MAPE ve kapsama oranı yüzde olarak. PSF 0.5, naive tahmin ve EPİAŞ planı tahmin aralığı vermiyor.",
             "",
             "| Veri | Test dönemi | Eğitim günü | Testteki tatil günü |", "|---|---|---|---|",
             sprintf("| %s | %s ile %s | %d | %d |", donemler$veri, tarih(donemler$ilk), tarih(donemler$son),
                     donemler$egitim, donemler$tatil),
             "",
             "| Veri | Yöntem | RMSE | MAPE | Kapsama %80 | Kapsama %95 | K | W |",
             "|---|---|---|---|---|---|---|---|", tablo,
             "",
             paste0("PSF 0.5 satırları ", psf05_tekrar, " çalıştırmanın ortalaması. K ve W sütunlarında bu çalıştırmalarda seçilen bütün değerler var. Çalıştırmalardaki en küçük ve en büyük hatalar:"),
             "", aralik), "karsilastirma/sonuclar.md")

cat("\nKaydedildi: karsilastirma/sonuclar.csv, psf05_calistirmalar.csv, gunluk_hatalar.csv ve sonuclar.md\n")
