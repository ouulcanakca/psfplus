# Makaleyi HTML ve PDF olarak derler. Paket klasöründe çalıştırılır: source("makale/derle.R")
# pandoc bulunamazsa Quarto'nun içindeki pandoc kullanılır. PDF için TinyTeX gerekir.

# Paket listeleri CRAN ana sitesi yerine yansıdan okunsun (ana site bu ağdan zaman aşımına uğruyor)
options(repos = c(CRAN = "https://cloud.r-project.org"))

if (!rmarkdown::pandoc_available()) {
  quarto_pandoc <- "C:/Program Files/Quarto/bin/tools"
  if (file.exists(file.path(quarto_pandoc, "pandoc.exe")))
    Sys.setenv(RSTUDIO_PANDOC = quarto_pandoc)
}

rmarkdown::render("makale/psfplus.Rmd", encoding = "UTF-8")
