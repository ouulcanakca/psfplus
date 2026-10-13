# İngiltere ve Galler yarım saatlik elektrik talebi (forecast::taylor), MW
# Paket klasöründe çalıştırılır: source("data-raw/taylor.R")
#
# Serinin zaman bilgisi yok. forecast paketinin belgesine göre veri 5 Haziran 2000 Pazartesi
# ile 27 Ağustos 2000 Pazar arasını kapsıyor. Bu aralıkta yaz saati geçişi olmadığı için
# her gün 48 değer.

source("data-raw/kontrol.R")

y <- as.numeric(forecast::taylor)
zaman <- as.POSIXct("2000-06-05 00:00", tz = "Europe/London") + (seq_along(y) - 1) * 1800
taylor_yuk <- data.frame(tarih = as.Date(format(zaman, "%Y-%m-%d", tz = "Europe/London")),
                         dilim = rep(1:48, length.out = length(y)), zaman = zaman, yuk = y)

gun_kontrol(taylor_yuk, 48)
cat("Tarih aralığı:", format(min(taylor_yuk$tarih)), "(", weekdays(min(taylor_yuk$tarih)), ") ile",
    format(max(taylor_yuk$tarih)), "(", weekdays(max(taylor_yuk$tarih)), ")\n")

dir.create("data-raw/temiz", showWarnings = FALSE)
saveRDS(taylor_yuk, "data-raw/temiz/taylor_yuk.rds")
