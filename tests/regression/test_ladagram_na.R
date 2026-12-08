# Regressionstest för kategorin "NA" i func_graf_ladagram() (funcVGR 0.5.0, beslut 2026-12-08).
# Användning: Rscript tests/regression/test_ladagram_na.R [paketkatalog]
# Ska misslyckas på grenen före rättningen och gå igenom efter. Skriver ingenting till disk.
# Före: texten "NA" och saknade värden gav nivån "NA" två gånger ("factor level is duplicated"),
# och med sort_by på namn sorterades "NA" in bland de andra namnen.
args <- commandArgs(trailingOnly = TRUE)
pkg <- normalizePath(if (length(args)) args[1] else ".", winslash = "/")
suppressMessages(pkgload::load_all(pkg, quiet = TRUE))

fel <- 0
kontroll <- function(namn, villkor) {
  ok <- isTRUE(tryCatch(villkor, error = function(e) FALSE))
  cat(if (ok) "OK  " else "FEL ", namn, "\n", sep = "")
  if (!ok) fel <<- fel + 1
}
# Kategoriernas ordning på axeln, som de ritas (vänster till höger)
kategorier <- function(p) {
  b <- ggplot2::ggplot_build(p)
  lab <- b$layout$panel_params[[1]]$x$get_labels()
  lab[!is.na(lab)]
}
rita <- function(...) suppressMessages(suppressWarnings(func_graf_ladagram(...)))

set.seed(1)
df <- data.frame(kat = rep(c("Z", "NA", NA, "A"), each = 5), grp = rep(c("g1", "NA", NA, "g2"), 5),
                 v = round(runif(20, 1, 10), 1), stringsAsFactors = FALSE)

p <- tryCatch(rita(df = df, x_value = "kat", y_value = "v"), error = function(e) e)
kontroll("texten \"NA\" och NA i x_value ger inget fel", inherits(p, "ggplot"))
if (inherits(p, "ggplot")) {
  k <- kategorier(p)
  kontroll("\"NA\" är en kategori", sum(k == "NA") == 1)
  kontroll("\"NA\" står sist utan sort_by", identical(tail(k, 1), "NA"))
}
for (s in c("name_asc", "name_desc", "value_asc", "value_desc")) {
  p <- tryCatch(rita(df = df, x_value = "kat", y_value = "v", sort_by = s), error = function(e) e)
  kontroll(paste0("sort_by = \"", s, "\": \"NA\" står sist"), inherits(p, "ggplot") && identical(tail(kategorier(p), 1), "NA"))
}
p <- tryCatch(rita(df = df, x_value = "kat", y_value = "v", sort_by = "name_asc"), error = function(e) e)
kontroll("sort_by = \"name_asc\": A före Z", inherits(p, "ggplot") && identical(head(kategorier(p), 2), c("A", "Z")))
# Bara saknade värden (ingen text "NA"): fungerade före, men "NA" sorterades in mellan A och Z
df2 <- df[!df$kat %in% "NA", ]
p <- tryCatch(rita(df = df2, x_value = "kat", y_value = "v", sort_by = "name_asc"), error = function(e) e)
kontroll("bara NA, sort_by = \"name_asc\": A, Z, NA", inherits(p, "ggplot") && identical(kategorier(p), c("A", "Z", "NA")))

# Grupp: texten "NA" och NA är en grå grupp; namngivna färger behöver ingen färg för "NA"
p <- tryCatch(rita(df = df, x_value = "kat", y_value = "v", group = "grp",
                   colors = c(g1 = "#1f77b4", g2 = "#ff7f0e")), error = function(e) e)
kontroll("texten \"NA\" och NA i group ger inget fel, och namngivna färger räcker", inherits(p, "ggplot"))
if (inherits(p, "ggplot")) {
  fill_skala <- Filter(function(s) "fill" %in% s$aesthetics, p$scales$scales)
  kontroll("gruppen \"NA\" är grå",
           length(fill_skala) == 1 && identical(unname(fill_skala[[1]]$palette(3)["NA"]), "grey50") ||
             any(ggplot2::ggplot_build(p)$data[[1]]$fill == "grey50"))
}

cat(if (fel == 0) "\nAlla kontroller gick igenom\n" else sprintf("\n%d kontroller misslyckades\n", fel))
quit(status = if (fel == 0) 0 else 1)
