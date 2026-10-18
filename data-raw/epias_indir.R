# EPİAŞ Şeffaflık Platformu'ndan ham veriyi indirir ve data-raw/epias_ham.rds dosyasına kaydeder.
# Paket klasöründe çalıştırılır: source("data-raw/epias_indir.R")
# Temizleme ayrı script'te: data-raw/epias.R
#
# İki seri indiriliyor:
#   Gerçek Zamanlı Tüketim (/v1/consumption/data/realtime-consumption), MWh
#   Yük Tahmin Planı (/v1/consumption/data/load-estimation-plan), EPİAŞ'ın ertesi gün için yaptığı tahmin
#
# Servis giriş istiyor. Script kullanıcı adını ve şifreyi konsoldan sorar, hiçbir yere kaydetmez.
# Kullanıcı adı istenirse EPIAS_KULLANICI ortam değişkenine yazılabilir.
# Servis belgesi: https://seffaflik.epias.com.tr/electricity-service/technical/tr/index.html
# Aynı servisleri kullanan Python paketi: https://github.com/Tideseed/eptr2
#
# Aylık istekler HTTP 429 (çok fazla istek) hatası verdiği için istekler yıllık ve aralarında bekleme var.
# İndirilen yıllar data-raw/epias_parcalar/ klasöründe saklanıyor, script yarıda kalırsa kaldığı yerden devam eder.

library(httr2)

baslangic <- as.Date("2016-01-01")
bitis <- Sys.Date() - 1   # veri 2 saat geriden geliyor, dün son tam gün
klasor <- "data-raw/epias_parcalar"
dir.create(klasor, showWarnings = FALSE)

# Türkiye saatiyle "2016-01-01T00:00:00+02:00" biçiminde tarih
tarih_metni <- function(gun, saat) {
  z <- as.POSIXct(paste(gun, saat), tz = "Europe/Istanbul")
  sub("(\\d{2})(\\d{2})$", "\\1:\\2", format(z, "%Y-%m-%dT%H:%M:%S%z"))
}

# Bir servisten iki tarih arasındaki veri, sonuç: date ve deger sütunlu tablo
istek <- function(servis, alan, ilk, son, tgt) {
  yanit <- request(paste0("https://seffaflik.epias.com.tr/electricity-service/v1/consumption/data/", servis)) |>
    req_headers(TGT = tgt, Accept = "application/json") |>
    req_body_json(list(startDate = tarih_metni(ilk, "00:00:00"), endDate = tarih_metni(son, "23:00:00"))) |>
    req_retry(max_tries = 5, backoff = function(i) 30 * i) |>   # 429 gelirse bekleyip tekrar dener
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

# 1. Giriş. TGT bilgisi 2 saat geçerli. Script aynı R oturumunda tekrar çalıştırılırsa yeniden giriş yapılmaz.
if (!exists("epias_tgt") || difftime(Sys.time(), epias_tgt$zaman, units = "mins") > 100) {
  kullanici <- Sys.getenv("EPIAS_KULLANICI")
  if (kullanici == "") kullanici <- readline("EPİAŞ kullanıcı adı (e-posta): ")
  epias_tgt <- list(zaman = Sys.time(), deger = request("https://giris.epias.com.tr/cas/v1/tickets") |>
                      req_headers(Accept = "text/plain") |>
                      req_body_form(username = kullanici, password = askpass::askpass("EPİAŞ şifresi: ")) |>
                      req_perform() |>
                      resp_body_string())
}

# 2. Yıllık parçalar halinde indirme. Tahmin planı indirilemezse tüketim yine kaydedilir.
ham_tuketim <- seri_indir("realtime-consumption", "consumption", epias_tgt$deger)
ham_plan <- tryCatch(seri_indir("load-estimation-plan", "lep", epias_tgt$deger), error = function(e) {
  message("Yük Tahmin Planı indirilemedi, sadece tüketim kaydediliyor: ", conditionMessage(e))
  NULL
})
cat("İndirilen satır sayısı: tüketim", nrow(ham_tuketim), "| tahmin planı", NROW(ham_plan), "\n")
saveRDS(list(tuketim = ham_tuketim, plan = ham_plan), "data-raw/epias_ham.rds")
