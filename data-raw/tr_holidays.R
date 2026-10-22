# Türkiye'deki resmî tatiller, 2016 ile 2026 arası. Sonuç paket verisi olarak data/tr_holidays.rda dosyasına kaydedilir.
# Paket klasöründe çalıştırılır: source("data-raw/tr_holidays.R")
#
# Sabit tatiller 2429 sayılı Ulusal Bayram ve Genel Tatiller Hakkında Kanun'a göre.
# Dini bayramların ilk günleri Diyanet İşleri Başkanlığı takviminden.
# Arifeler öğleden sonra tatil olduğu için half_day = TRUE ile ayrıca işaretlenir.
# Adlar İngilizce ve ASCII, çünkü paket verisindeki ASCII dışı karakterler R CMD check notu veriyor.

yillar <- 2016:2026

sabit <- data.frame(
  ay_gun = c("01-01", "04-23", "05-01", "05-19", "07-15", "08-30", "10-28", "10-29"),
  name = c("New Year's Day", "National Sovereignty and Children's Day", "Labour and Solidarity Day",
           "Commemoration of Ataturk, Youth and Sports Day", "Democracy and National Unity Day",
           "Victory Day", "Republic Day eve", "Republic Day"),
  half_day = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE))

sabit_tatiller <- do.call(rbind, lapply(yillar, function(y) {
  s <- sabit
  if (y < 2017) s <- s[s$ay_gun != "07-15", ]   # 15 Temmuz 2017'den beri tatil
  data.frame(date = as.Date(paste0(y, "-", s$ay_gun)), name = s$name, half_day = s$half_day)
}))

# Bayramların ilk günü
ramazan <- as.Date(c("2016-07-05", "2017-06-25", "2018-06-15", "2019-06-04", "2020-05-24", "2021-05-13",
                     "2022-05-02", "2023-04-21", "2024-04-10", "2025-03-30", "2026-03-20"))
kurban <- as.Date(c("2016-09-12", "2017-09-01", "2018-08-21", "2019-08-11", "2020-07-31", "2021-07-20",
                    "2022-07-09", "2023-06-28", "2024-06-16", "2025-06-06", "2026-05-27"))

# Arife ve bayram günleri
bayram <- function(ilk, gun_sayisi, ad) {
  rbind(data.frame(date = ilk - 1, name = paste(ad, "eve"), half_day = TRUE),
        data.frame(date = rep(ilk, each = gun_sayisi) + 0:(gun_sayisi - 1), name = ad, half_day = FALSE))
}
dini <- rbind(bayram(ramazan, 3, "Eid al-Fitr (Ramazan Bayrami)"),
              bayram(kurban, 4, "Eid al-Adha (Kurban Bayrami)"))

tum <- rbind(sabit_tatiller, dini)
tum <- tum[order(tum$date, tum$half_day), ]

# Aynı güne denk gelen iki tatil tek satırda birleştirilir. Biri tam gün ise gün tam gün sayılır.
# 2022'de 1 Mayıs Ramazan Bayramı arifesine, 2023'te 23 Nisan Ramazan Bayramı'nın 3. gününe denk geliyor.
tr_holidays <- do.call(rbind, lapply(split(tum, tum$date), function(g)
  data.frame(date = g$date[1], name = paste(g$name, collapse = " and "), half_day = all(g$half_day))))
rownames(tr_holidays) <- NULL

cat("Satır sayısı:", nrow(tr_holidays), "| tam gün:", sum(!tr_holidays$half_day),
    "| yarım gün (arife):", sum(tr_holidays$half_day), "\n")
cat("Aynı güne denk gelen tatiller:\n")
print(tr_holidays[tr_holidays$date %in% tum$date[duplicated(tum$date)], ])

dir.create("data", showWarnings = FALSE)
save(tr_holidays, file = "data/tr_holidays.rda", compress = "bzip2", version = 2)
