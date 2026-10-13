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

# Bir servisten bir aylık veri, sonuç: date ve deger sütunlu tablo
ay_indir <- function(servis, alan, ilk, son, tgt) {
  yanit <- request(paste0("https://seffaflik.epias.com.tr/electricity-service/v1/consumption/data/", servis)) |>
    req_headers(TGT = tgt, Accept = "application/json") |>
    req_body_json(list(startDate = tarih_metni(ilk, "00:00:00"), endDate = tarih_metni(son, "23:00:00"),
                       page = list(number = 1, size = 1000))) |>
    req_retry(max_tries = 3) |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE)
  if (!is.null(yanit$page$total) && yanit$page$total > 1000)
    stop(format(ilk), " ayında 1000'den fazla satır var, sayfalama gerekiyor.")
  data.frame(date = yanit$items$date, deger = yanit$items[[alan]])
}

seri_indir <- function(servis, alan, tgt) {
  aylar <- seq(as.Date(format(baslangic, "%Y-%m-01")), bitis, by = "month")
  parcalar <- lapply(seq_along(aylar), function(i) {
    son <- min(seq(aylar[i], by = "month", length.out = 2)[2] - 1, bitis)
    cat(servis, format(aylar[i], "%Y-%m"), "\r")
    ay_indir(servis, alan, aylar[i], son, tgt)
  })
  cat("\n")
  do.call(rbind, parcalar)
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

# 1. Giriş. Alınan TGT bilgisi 2 saat geçerli.
kullanici <- Sys.getenv("EPIAS_KULLANICI")
if (kullanici == "") kullanici <- readline("EPİAŞ kullanıcı adı (e-posta): ")
tgt <- request("https://giris.epias.com.tr/cas/v1/tickets") |>
  req_headers(Accept = "text/plain") |>
  req_body_form(username = kullanici, password = askpass::askpass("EPİAŞ şifresi: ")) |>
  req_perform() |>
  resp_body_string()

# 2. Aylık parçalar halinde indirme
ham_tuketim <- seri_indir("realtime-consumption", "consumption", tgt)
ham_plan <- seri_indir("load-estimation-plan", "lep", tgt)
cat("İndirilen satır sayısı: tüketim", nrow(ham_tuketim), "| tahmin planı", nrow(ham_plan), "\n")
saveRDS(list(tuketim = ham_tuketim, plan = ham_plan), "data-raw/epias_ham.rds")

# 3. Düzenleme ve kontrol
tuketim <- saatlik_duzenle(ham_tuketim, "yuk")
plan <- saatlik_duzenle(ham_plan, "yuk_tahmin_plani")
epias_yuk <- merge(tuketim[, c("tarih", "dilim", "zaman", "yuk")], plan[, c("tarih", "dilim", "yuk_tahmin_plani")],
                   by = c("tarih", "dilim"), all.x = TRUE)
epias_yuk <- epias_yuk[order(epias_yuk$tarih, epias_yuk$dilim), ]
rownames(epias_yuk) <- NULL
gun_kontrol(epias_yuk, 24)
cat("Tarih aralığı:", format(min(epias_yuk$tarih)), "ile", format(max(epias_yuk$tarih)),
    "| tahmin planı olmayan saat:", sum(is.na(epias_yuk$yuk_tahmin_plani)), "\n")

dir.create("data-raw/temiz", showWarnings = FALSE)
saveRDS(epias_yuk, "data-raw/temiz/epias_yuk.rds")
