# Regressionstest för klassetiketterna i func_graf_karta() (funcVGR 0.5.0).
# Användning: Rscript tests/regression/test_karta_klasser.R [paketkatalog]
# Ska misslyckas på grenen före rättningen (2026-12-08) och gå igenom efter. Skriver ingenting till disk.
# Före: etiketterna med decimaler slutade på nästa gräns ("4,9 - 5,9", "5,9 - 6,9"), så samma värde stod
# i två etiketter; ett värde på en gräns färgades i klassen ovanför etiketten man väntar sig; och
# klassningen använde det oavrundade värdet medan etiketten visade det avrundade.
args <- commandArgs(trailingOnly = TRUE)
pkg <- normalizePath(if (length(args)) args[1] else ".", winslash = "/")
suppressMessages(pkgload::load_all(pkg, quiet = TRUE))

fel <- 0
kontroll <- function(namn, villkor) {
  ok <- isTRUE(tryCatch(villkor, error = function(e) FALSE))
  cat(if (ok) "OK  " else "FEL ", namn, "\n", sep = "")
  if (!ok) fel <<- fel + 1
}

# Ett rutnät av kvadrater som karta, ett värde per ruta
karta <- function(varden, ...) {
  rutor <- lapply(seq_along(varden), function(i)
    sf::st_polygon(list(rbind(c(i, 0), c(i + 1, 0), c(i + 1, 1), c(i, 1), c(i, 0)))))
  df <- sf::st_sf(id = seq_along(varden), varde = varden, geom = sf::st_sfc(rutor, crs = 3006))
  p <- suppressMessages(suppressWarnings(func_graf_karta(df = df, df_value = "varde", basemap = df,
                                                          geom_col = "geom", data_label_show = FALSE, ...)))
  b <- ggplot2::ggplot_build(p)
  lager <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomSf"), logical(1)))
  # Kategori per ruta i den ordning rutorna ritas
  list(etiketter = levels(p$layers[[lager[length(lager)]]]$data$category %||% p$data$category),
       kategori = as.character((p$layers[[lager[length(lager)]]]$data %||% p$data)$category))
}

# Egna gränser 4, 5, 6, 7 och värden med en decimal: etiketterna ska inte överlappa
k <- karta(c(3.5, 4.0, 4.9, 4.96, 5.0, 5.9, 6.0, 6.95, 7.2), breaks_method = "custom",
           breaks_custom = c(4, 5, 6, 7), breaks_decimals = 1)
kontroll("etiketterna är < 4,0 / 4,0 - 4,9 / 5,0 - 5,9 / 6,0 - 6,9 / 7,0 +",
         identical(k$etiketter, c("< 4,0", "4,0 - 4,9", "5,0 - 5,9", "6,0 - 6,9", "7,0 +")))
kontroll("4,9 hamnar i 4,0 - 4,9", identical(k$kategori[3], "4,0 - 4,9"))
kontroll("4,96 (visas 5,0) hamnar i 5,0 - 5,9", identical(k$kategori[4], "5,0 - 5,9"))
kontroll("5,0 hamnar i 5,0 - 5,9", identical(k$kategori[5], "5,0 - 5,9"))
kontroll("6,95 (visas 7,0) hamnar i 7,0 +", identical(k$kategori[8], "7,0 +"))

# Gränser med decimaler (som af_06 först använde): ingen etikett delar en siffra med nästa
k2 <- karta(c(3.5, 4.5, 5.5, 6.5, 7.5), breaks_method = "custom", breaks_custom = c(4, 4.9, 5.9, 6.9),
            breaks_decimals = 1)
kontroll("gränser 4,9/5,9/6,9 ger < 4,0 / 4,0 - 4,8 / 4,9 - 5,8 / 5,9 - 6,8 / 6,9 +",
         identical(k2$etiketter, c("< 4,0", "4,0 - 4,8", "4,9 - 5,8", "5,9 - 6,8", "6,9 +")))

# Heltal: oförändrat ("lower - upper-1")
k3 <- karta(c(1, 3, 5, 7, 9, 11), breaks_method = "custom", breaks_custom = c(4, 8))
kontroll("heltal med heltalsgränser är oförändrade (< 4 / 4 - 7 / 8 +)",
         identical(k3$etiketter, c("< 4", "4 - 7", "8 +")))

cat(if (fel == 0) "\nAlla kontroller gick igenom\n" else sprintf("\n%d kontroller misslyckades\n", fel))
quit(status = if (fel == 0) 0 else 1)
