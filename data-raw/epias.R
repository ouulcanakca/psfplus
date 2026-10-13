# Türkiye saatlik elektrik tüketimi (MWh), EPİAŞ Şeffaflık Platformu, 2016'dan düne kadar
# Paket klasöründe çalıştırılır: source("data-raw/epias.R")
#
# İki seri indiriliyor:
#   yuk                Gerçek Zamanlı Tüketim (/v1/consumption/data/realtime-consumption)
#   yuk_tahmin_plani   EPİAŞ'ın ertesi gün için yaptığı Yük Tahmin Planı (/v1/consumption/data/load-estimation-plan),
#                      ileride psfplus tahminleriyle karşılaştırmak için
#
# Servis giriş istiyor. Betik kullanıcı adını ve şifreyi konsoldan sorar, hiçbir yere kaydetmez.
# Kullanıcı adı istenirse EPIAS_KULLANICI ortam değişkenine yazılabilir.
# Servis belgesi: https://seffaflik.epias.com.tr/electricity-service/technical/tr/index.html
# Aynı servisleri kullanan Python paketi: https://github.com/Tideseed/eptr2
#
# Tarihler Türkiye saatiyle geliyor. Eylül 2016'ya kadar Türkiye'de yaz saati uygulandığı için
# 27 Mart 2016 23 saat sürdü. Eksik kalan saat komşu saatlerden doğrusal olarak dolduruluyor,
# tekrar eden saat olursa ortalaması alınıyor. Yapılan her düzeltme ekrana yazılıyor.

library(httr2)
source("data-raw/kontrol.R")

baslangic <- as.Date("2016-01-01")
bitis <- Sys.Date() - 1   # veri 2 saat geriden geliyor, dün son tam gün

# Türkiye saatiyle "2016-01-01T00:00:00+02:00" biçiminde tarih
tarih_metni <- function(gun, saat) {
  z <- as.POSIXct(paste(gun, saat), tz = "Europe/Istanbul")
  sub("(\\d{2})(\\d{2})$", "\\1:\\2", format(z, "%Y-%m-%dT%H:%M:%S%z"))
}

# İndirilen yıllar burada saklanıyor. Betik yarıda kalırsa tekrar çalıştırıldığında kaldığı yerden devam eder.
klasor <- "data-raw/epias_parcalar"
dir.create(klasor, showWarnings = FALSE)

# Bir servisten iki tarih arasındaki veri, sonuç: date ve deger sütunlu tablo
istek <- function(servis, alan, ilk, son, tgt) {
  yanit <- request(paste0("https://seffaflik.epias.com.tr/electricity-service/v1/consumption/data/", servis)) |>
    req_headers(TGT = tgt, Accept = "application/json") |>
    req_body_json(list(startDate = tarih_metni(ilk, "00:00:00"), endDate = tarih_metni(son, "23:00:00"))) |>
    req_retry(max_tries = 5, backoff = function(i) 30 * i) |>   # 429 (çok fazla istek) gelirse bekleyip tekrar dener
    req_perform() |>
    resp_body_json(simplifyVector = TRUE)
  Sys.sleep(3)   # servisi yormamak için istekler arasında kısa bekleme
  beklenen <- as.numeric(son - ilk + 1) * 24
  if (length(yanit$items$date) < 0.9 * beklenen)
    stop(servis, " için ", format(ilk), " ile ", format(son), " arasında ", length(yanit$items$date),
         " satır geldi, yaklaşık ", beklenen, " bekleniyordu.")
  data.frame(date = yanit$items$date, deger = yanit$items[[alan]])
}

# Bir yıllık veri. Servis bir yıllık aralığı kabul etmezse yıl aylara bölünür.
yil_indir <- function(servis, alan, yil, tgt) {
  dosya <- file.path(klasor, paste0(servis, "_", yil, ".rds"))
  if (file.exists(dosya) && yil < as.integer(format(bitis, "%Y")))
    return(readRDS(dosya))
  ilk <- max(as.Date(paste0(yil, "-01-01")), baslangic)
  son <- min(as.Date(paste0(yil, "-12-31")), bitis)
  cat("İndiriliyor:", servis, yil, "\n")
  parca <- tryCatch(istek(servis, alan, ilk, son, tgt), httr2_http_400 = function(e) {
    aylar <- seq(ilk, son, by = "month")
    do.call(rbind, lapply(aylar, function(a) istek(servis, alan, a, min(seq(a, by = "month", length.out = 2)[2] - 1, son), tgt)))
  })
  saveRDS(parca, dosya)
  parca
}

seri_indir <- function(servis, alan, tgt) {
  yillar <- as.integer(format(baslangic, "%Y")):as.integer(format(bitis, "%Y"))
  do.call(rbind, lapply(yillar, function(y) yil_indir(servis, alan, y, tgt)))
}

# Ham seriyi her gün 24 saat olacak biçimde düzenler (dilim 1 = 00:00 ile 01:00 arası)
saatlik_duzenle <- function(ham, ad) {
  zaman <- as.POSIXct(sub("([+-]\\d{2}):(\\d{2})$", "\\1\\2", ham$date), format = "%Y-%m-%dT%H:%M:%S%z",
                      tz = "Europe/Istanbul")
  veri <- data.frame(tarih = as.Date(format(zaman, "%Y-%m-%d")), dilim = as.integer(format(zaman, "%H")) + 1L,
                     zaman = zaman, deger = ham$deger)

  # Tekrar eden saat varsa ortalaması alınır
  anahtar <- paste(veri$tarih, sprintf("%02d:00", veri$dilim - 1))
  tekrar <- unique(anahtar[duplicated(anahtar)])
  if (length(tekrar) > 0) {
    cat(ad, "tekrar eden saatler (ortalaması alındı):", paste(tekrar, collapse = ", "), "\n")
    ort <- tapply(veri$deger, anahtar, mean)
    veri <- veri[!duplicated(anahtar), ]
    veri$deger <- as.numeric(ort[paste(veri$tarih, sprintf("%02d:00", veri$dilim - 1))])
  }

  # Her gün için 24 saatlik tam tablo, eksik saatler komşu saatlerden doldurulur
  izgara <- expand.grid(dilim = 1:24, tarih = seq(min(veri$tarih), max(veri$tarih), by = "day"))
  izgara <- merge(izgara, veri, by = c("tarih", "dilim"), all.x = TRUE)
  izgara <- izgara[order(izgara$tarih, izgara$dilim), ]   # merge saatleri metin gibi sıralıyor
  eksik <- which(is.na(izgara$deger))
  if (length(eksik) > 0) {
    cat(ad, "eksik saatler (komşu saatlerden dolduruldu):",
        paste(izgara$tarih[eksik], sprintf("%02d:00", izgara$dilim[eksik] - 1), collapse = ", "), "\n")
    izgara$deger[eksik] <- approx(seq_len(nrow(izgara))[-eksik], izgara$deger[-eksik], xout = eksik, rule = 2)$y
  }
  names(izgara)[names(izgara) == "deger"] <- ad
  izgara
}

# 1. Giriş. TGT bilgisi 2 saat geçerli. Betik aynı R oturumunda tekrar çalıştırılırsa yeniden giriş yapılmaz.
if (!exists("epias_tgt") || difftime(Sys.time(), epias_tgt$zaman, units = "mins") > 100) {
  kullanici <- Sys.getenv("EPIAS_KULLANICI")
  if (kullanici == "") kullanici <- readline("EPİAŞ kullanıcı adı (e-posta): ")
  epias_tgt <- list(zaman = Sys.time(), deger = request("https://giris.epias.com.tr/cas/v1/tickets") |>
                      req_headers(Accept = "text/plain") |>
                      req_body_form(username = kullanici, password = askpass::askpass("EPİAŞ şifresi: ")) |>
                      req_perform() |>
                      resp_body_string())
}
tgt <- epias_tgt$deger

# 2. Yıllık parçalar halinde indirme. Tahmin planı indirilemezse tüketim yine kaydedilir.
ham_tuketim <- seri_indir("realtime-consumption", "consumption", tgt)
ham_plan <- tryCatch(seri_indir("load-estimation-plan", "lep", tgt), error = function(e) {
  message("Yük Tahmin Planı indirilemedi, sadece tüketim kaydediliyor: ", conditionMessage(e))
  NULL
})
cat("İndirilen satır sayısı: tüketim", nrow(ham_tuketim), "| tahmin planı", NROW(ham_plan), "\n")
saveRDS(list(tuketim = ham_tuketim, plan = ham_plan), "data-raw/epias_ham.rds")

# 3. Düzenleme ve kontrol
epias_yuk <- saatlik_duzenle(ham_tuketim, "yuk")[, c("tarih", "dilim", "zaman", "yuk")]
if (!is.null(ham_plan)) {
  plan <- saatlik_duzenle(ham_plan, "yuk_tahmin_plani")
  epias_yuk <- merge(epias_yuk, plan[, c("tarih", "dilim", "yuk_tahmin_plani")], by = c("tarih", "dilim"), all.x = TRUE)
  epias_yuk <- epias_yuk[order(epias_yuk$tarih, epias_yuk$dilim), ]
}
rownames(epias_yuk) <- NULL
gun_kontrol(epias_yuk, 24)
cat("Tarih aralığı:", format(min(epias_yuk$tarih)), "ile", format(max(epias_yuk$tarih)), "\n")
if (!is.null(epias_yuk$yuk_tahmin_plani))
  cat("Tahmin planı olmayan saat:", sum(is.na(epias_yuk$yuk_tahmin_plani)), "\n")

dir.create("data-raw/temiz", showWarnings = FALSE)
saveRDS(epias_yuk, "data-raw/temiz/epias_yuk.rds")
