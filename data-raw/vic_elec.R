# Avustralya, Victoria eyaleti yarım saatlik elektrik talebi (tsibbledata::vic_elec), 2012 ile 2014
# Paket klasöründe çalıştırılır: source("data-raw/vic_elec.R")
#
# Veri Melbourne yerel saatinde. Yaz saati geçişlerinde yerel günler 46 ya da 50 değer içeriyor.
# Elektrik piyasası yaz saati olmayan AEST (UTC+10) kullanıyor. Zaman AEST'ye çevrilince her gün 48 değer oluyor.

source("data-raw/kontrol.R")

v <- as.data.frame(tsibbledata::vic_elec)
cat("Yerel tarihe göre günlerdeki değer sayısı:\n")
print(table(table(v$Date)))

zaman <- v$Time
attr(zaman, "tzone") <- "Etc/GMT-10"   # sabit UTC+10, an değişmiyor
vic <- data.frame(tarih = as.Date(format(zaman, "%Y-%m-%d")), zaman = zaman,
                  yuk = v$Demand, sicaklik = v$Temperature)

# Tatil bilgisi yerel tarihe göre verilmiş, AEST tarihine aktarılıyor
vic$tatil <- vic$tarih %in% unique(v$Date[v$Holiday])

# Seri yerel saatle başlayıp bittiği için AEST'de ilk ve son gün yarım kalıyor, bu iki gün atılıyor
gun_basina <- table(vic$tarih)
cat("AEST'de yarım kalan günler:", paste(names(gun_basina)[gun_basina != 48], collapse = ", "), "\n")
vic <- vic[vic$tarih %in% as.Date(names(gun_basina)[gun_basina == 48]), ]

vic$dilim <- as.integer(format(vic$zaman, "%H")) * 2L + as.integer(format(vic$zaman, "%M")) %/% 30L + 1L
vic <- vic[order(vic$zaman), c("tarih", "dilim", "zaman", "yuk", "sicaklik", "tatil")]
rownames(vic) <- NULL

gun_kontrol(vic, 48)
cat("Tarih aralığı:", format(min(vic$tarih)), "ile", format(max(vic$tarih)), "| tatil günü:",
    length(unique(vic$tarih[vic$tatil])), "\n")

dir.create("data-raw/temiz", showWarnings = FALSE)
saveRDS(vic, "data-raw/temiz/vic_elec_yuk.rds")
