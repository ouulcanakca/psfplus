# k-means'in C ile yazılan sürümü ile stats::kmeans() karşılaştırması
# Paket klasöründe çalıştırılır: source("karsilastirma/c_hiz.R")
# Çıktı: karsilastirma/c_hiz.md
#
# Türkiye verisinde takvimli psf() ve evaluate() dört şekilde çalıştırılır: stats::kmeans() ile
# (R'ın Fortran kodu), C ile tek iş parçacığında, C ile çekirdek sayısının yarısı kadar ve çekirdek
# sayısı kadar iş parçacığında. Sürelerle birlikte seçilen K ve W, W hataları, tahminler ve evaluate()
# sonuçlarının stats::kmeans() ile aynı olup olmadığı yazılır. Script yaklaşık 8 dakika sürer.
#
# pkgload::load_all() C kodunu optimizasyonsuz derlediği için ölçüm yanıltıcı olur. Bu yüzden paket
# R CMD INSTALL ile, yani gerçek kurulumdaki gibi derlenip geçici bir klasöre kurulur. Kurulum için
# Windows'ta Rtools gerekir.

gecici <- file.path(tempdir(), "psfplus_kutuphane")
dir.create(gecici, showWarnings = FALSE)
install.packages(".", repos = NULL, type = "source", lib = gecici, quiet = TRUE)
library(psfplus, lib.loc = gecici)
epias <- readRDS("data-raw/temiz/epias_yuk.rds")
cekirdek <- parallel::detectCores()

calistir <- function(use_c, threads) {
  options(psfplus.use_c = use_c, psfplus.threads = threads)
  t1 <- system.time(p <- psf(epias$yuk, cycle = 24, dates = epias$tarih,
                             holidays = tr_holidays$date))[["elapsed"]]
  t2 <- system.time(ev <- evaluate(epias$yuk, cycle = 24, dates = epias$tarih,
                                   holidays = tr_holidays$date))[["elapsed"]]
  list(psf = t1, evaluate = t2, model = p, tahmin = predict(p, n.ahead = 24, level = c(80, 95)), ev = ev)
}

yari <- max(1L, cekirdek %/% 2L)
durumlar <- list(list(ad = "stats::kmeans (Fortran)", use_c = FALSE, threads = 1L),
                 list(ad = "C, 1 iş parçacığı", use_c = TRUE, threads = 1L),
                 list(ad = sprintf("C, %d iş parçacığı (varsayılan)", yari), use_c = TRUE, threads = yari),
                 list(ad = sprintf("C, %d iş parçacığı", cekirdek), use_c = TRUE, threads = cekirdek))
# Bilgisayarın o anki yükü süreleri değiştirebildiği için her durum iki tur, sırayla çalıştırılır.
# Tabloya iki süreden kısa olanı yazılır.
sonuc <- lapply(durumlar, function(d) c(d, list(psf = Inf, evaluate = Inf)))
for (tur in 1:2) for (i in seq_along(durumlar)) {
  d <- durumlar[[i]]
  cat(tur, ". tur: ", d$ad, "\n", sep = "")
  r <- calistir(d$use_c, d$threads)
  sonuc[[i]]$psf <- min(sonuc[[i]]$psf, r$psf)
  sonuc[[i]]$evaluate <- min(sonuc[[i]]$evaluate, r$evaluate)
  if (tur == 1) sonuc[[i]][c("model", "tahmin", "ev")] <- r[c("model", "tahmin", "ev")]
}
options(psfplus.use_c = NULL, psfplus.threads = NULL)

# Sonuçlar stats::kmeans() ile aynı mı?
ref <- sonuc[[1]]
ayni <- function(s) {
  model <- identical(s$model$k, ref$model$k) && identical(s$model$w, ref$model$w) &&
    isTRUE(all.equal(s$model$w_errors, ref$model$w_errors))
  tahmin <- isTRUE(all.equal(s$tahmin, ref$tahmin))
  degerlendirme <- isTRUE(all.equal(s$ev$forecast, ref$ev$forecast)) &&
    isTRUE(all.equal(s$ev$summary, ref$ev$summary)) && isTRUE(all.equal(s$ev$coverage, ref$ev$coverage))
  if (model && tahmin && degerlendirme) "Aynı" else
    paste("Farklı:", paste(c("model", "tahmin", "evaluate")[!c(model, tahmin, degerlendirme)], collapse = ", "))
}

virgul <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
satirlar <- vapply(sonuc, function(s) sprintf("| %s | %s | %s | %s | %s | %s |", s$ad, virgul(s$psf),
                                              virgul(s$evaluate), virgul(ref$psf / s$psf),
                                              virgul(ref$evaluate / s$evaluate), ayni(s)), character(1))
print(do.call(rbind, lapply(sonuc, function(s) data.frame(yontem = s$ad, psf = s$psf, evaluate = s$evaluate))))

writeLines(c("# k-means'in C sürümü: süre karşılaştırması", "",
             paste0("Bu dosya `karsilastirma/c_hiz.R` ile üretildi (", format(Sys.Date(), "%d.%m.%Y"), "). ",
                    R.version.string, ", ", cekirdek, " mantıksal çekirdek."), "",
             "Türkiye verisi (3.938 gün, saatlik), takvimli model. Süreler saniye, her durum iki tur çalıştırıldı ve kısa olan süre yazıldı. Hızlanma, stats::kmeans() süresinin o satırdaki süreye oranı.",
             "",
             "| k-means | psf() | evaluate() | psf() hızlanma | evaluate() hızlanma | Sonuç stats::kmeans() ile |",
             "|---|---|---|---|---|---|", satirlar, "",
             sprintf("Seçilen K = %d, W = %d. evaluate() MAPE yüzde %s, yüzde 80 aralığın kapsaması yüzde %s.",
                     ref$model$k, ref$model$w, virgul(ref$ev$summary$MAPE[1], 2),
                     virgul(ref$ev$coverage$coverage[1], 1))),
           "karsilastirma/c_hiz.md")
cat("Kaydedildi: karsilastirma/c_hiz.md\n")
