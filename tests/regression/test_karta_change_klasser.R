# Regressionstest för klassetiketterna i func_graf_karta_change() (funcVGR 0.5.0, 2026-12-08).
# Användning: Rscript tests/regression/test_karta_change_klasser.R [paketkatalog]
# Ska misslyckas på grenen före rättningen och gå igenom efter. Skriver ingenting till disk.
# Före: etiketter med decimaler överlappade ("4,9 – 5,9"), breaks_round_labels flyttade upp den
# nedre gränsen, och förändringen klassades oavrundad. Samma regel som func_graf_karta.
args <- commandArgs(trailingOnly = TRUE)
pkg <- normalizePath(if (length(args)) args[1] else ".", winslash = "/")
suppressMessages(pkgload::load_all(pkg, quiet = TRUE))

fel <- 0
kontroll <- function(namn, villkor) {
  ok <- isTRUE(tryCatch(villkor, error = function(e) FALSE))
  cat(if (ok) "OK  " else "FEL ", namn, "\n", sep = "")
  if (!ok) fel <<- fel + 1
}

# Ett område per förändring: år 1 = 0, år 2 = förändringen
karta <- function(forandring, ...) {
  n <- length(forandring)
  rutor <- lapply(seq_len(n), function(i) sf::st_polygon(list(rbind(c(i, 0), c(i + 1, 0), c(i + 1, 1), c(i, 1), c(i, 0)))))
  df <- sf::st_sf(id = rep(seq_len(n), 2), ar = rep(c(2020, 2024), each = n),
                  varde = c(rep(0, n), forandring), geom = sf::st_sfc(c(rutor, rutor), crs = 3006))
  p <- suppressMessages(suppressWarnings(func_graf_karta_change(df = df, df_value = "varde", year_column = "ar",
                                                                 basemap = df[df$ar == 2020, ], geom_col = "geom",
                                                                 data_label_show = FALSE, ...)))
  lager <- Filter(function(l) is.data.frame(l$data) && "category" %in% names(l$data), p$layers)
  d <- lager[[length(lager)]]$data
  list(etiketter = levels(d$category), kategori = setNames(as.character(d$category), d$value_diff))
}

v <- c(3.5, 4.0, 4.9, 4.96, 5.0, 5.9, 6.0, 6.95, 7.2)
k <- karta(v, breaks_method = "custom", breaks_custom = c(4, 5, 6, 7), breaks_decimals = 1)
kontroll("etiketterna är < 4,0 / 4,0 – 4,9 / 5,0 – 5,9 / 6,0 – 6,9 / 7,0 +",
         identical(k$etiketter, c("< 4,0", "4,0 – 4,9", "5,0 – 5,9", "6,0 – 6,9", "7,0 +")))
kontroll("4,96 (visas 5,0) hamnar i 5,0 – 5,9", identical(unname(k$kategori["4.96"]), "5,0 – 5,9"))

k2 <- karta(v, breaks_method = "custom", breaks_custom = c(4, 4.9, 5.9, 6.9), breaks_decimals = 1)
kontroll("gränser 4,9/5,9/6,9 överlappar inte: 4,0 – 4,8 / 4,9 – 5,8 / 5,9 – 6,8",
         identical(k2$etiketter, c("< 4,0", "4,0 – 4,8", "4,9 – 5,8", "5,9 – 6,8", "6,9 +")))
k3 <- karta(v, breaks_method = "custom", breaks_custom = c(4, 4.9, 5.9, 6.9), breaks_decimals = 1,
            breaks_round_labels = TRUE)
kontroll("breaks_round_labels = TRUE ger samma etiketter (används inte längre)", identical(k3$etiketter, k2$etiketter))
kontroll("heltal med heltalsgränser oförändrade (< 4 / 4 – 7 / 8 +)",
         identical(karta(c(1, 3, 5, 7, 9, 11), breaks_method = "custom", breaks_custom = c(4, 8))$etiketter,
                   c("< 4", "4 – 7", "8 +")))

cat(if (fel == 0) "\nAlla kontroller gick igenom\n" else sprintf("\n%d kontroller misslyckades\n", fel))
quit(status = if (fel == 0) 0 else 1)
