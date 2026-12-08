# ------------------------------------------------------------
# TRIN 1 - INDLÆS DEN SIMULEREDE KØRSEL
# ------------------------------------------------------------
library(DBI)
library(RMariaDB)

# Forbindelse til MySQL
wc <- dbConnect(
  MariaDB(),
  host = "127.0.0.1",
  port = 3306,
  user = "dallocal",
  password = Sys.getenv("DB_PASSWORD"),
  dbname = "Biler"
)

# Indlæs de nye scrapingdata
koersel2 <- readRDS("Peugeot_208_Bilbasen.rds")

# Konverter priser til numeriske værdier
koersel2$pris_dkk <- as.numeric(koersel2$pris)

# Omdan registreringsmåned til en dato
koersel2$reg_dato <- as.Date(
  paste0("01/", koersel2$reg_dato),
  format = "%d/%m/%Y"
)

# Bevar tidspunktet fra scraping
koersel2$scrapedate <- as.POSIXct(
  koersel2$scrapedate,
  tz = "UTC"
)

# Kontrollér antal biler og dubletter
print(c(
  biler = nrow(koersel2),
  dubletter = sum(duplicated(koersel2$carid))
))

# Kontrollér datoen
print(unique(koersel2$scrapedate))

# ------------------------------------------------------------
# TRIN 2 - HENT EKSISTERENDE BILER FRA DATABASEN
# ------------------------------------------------------------

# Hent alle eksisterende bil-ID'er
koersel1 <- dbGetQuery(wc, "SELECT carid FROM biler")

# ------------------------------------------------------------
# TRIN 3 - FIND DE NYE BILER
# ------------------------------------------------------------

nyeBiler <- koersel2[
  !(koersel2$carid %in% koersel1$carid),
]

print(nyeBiler[c("carid", "model", "pris_dkk")])

# ------------------------------------------------------------
# TRIN 4 - FIND NYE OG ÆNDREDE PRISER
# ------------------------------------------------------------

# Hent den senest registrerede pris for hver bil
senestePriser <- dbGetQuery(wc, "
SELECT p.carid, p.pris_dkk
FROM prishistorik p
JOIN (
  SELECT carid, MAX(scrapedate) AS scrapedate
  FROM prishistorik
  GROUP BY carid
) s
ON p.carid = s.carid
AND p.scrapedate = s.scrapedate
")

# Find den tidligere pris for hver bil
tidligerePris <- senestePriser$pris_dkk[
  match(koersel2$carid, senestePriser$carid)
]

# Udvælg nye biler og biler med ændret pris
nyePriser <- koersel2[
  !is.na(koersel2$pris_dkk) &
  (is.na(tidligerePris) |
  koersel2$pris_dkk != tidligerePris),
  c("carid", "scrapedate", "pris_dkk")
]

cat("Nye prisobservationer:", nrow(nyePriser), "\n")

# ------------------------------------------------------------
# TRIN 8 - KLARGØR NYE BILER OG FORHANDLERE
# ------------------------------------------------------------

# Hent eksisterende forhandlere
eksisterendeForhandlere <- dbGetQuery(
  wc, "SELECT cvr FROM forhandlere"
)

# Find nye forhandlere
nyeForhandlere <- koersel2[
  !is.na(koersel2$cvr) &
  !(koersel2$cvr %in% eksisterendeForhandlere$cvr),
  c("cvr", "forhandler")
]

# Fjern dubletter
nyeForhandlere <- nyeForhandlere[
  !duplicated(nyeForhandlere$cvr),
]

# Vælg kolonnerne til tabellen biler
nyeBilerTilSQL <- nyeBiler[c(
  "carid",
  "maerke",
  "model",
  "reg_dato",
  "adresse",
  "link",
  "cvr"
)]

# Tilpas navnet til databasen
names(nyeBilerTilSQL)[7] <- "forhandler_id"


# ------------------------------------------------------------
# TRIN 9 - GEM ÆNDRINGERNE I DATABASEN
# ------------------------------------------------------------

# Gem ændringerne samlet.
# Hvis noget fejler, rulles ændringerne tilbage.

dbWithTransaction(wc, {

  # Indsæt nye forhandlere
  if (nrow(nyeForhandlere) > 0) {
    dbAppendTable(wc, "forhandlere", nyeForhandlere)
  }

  # Indsæt nye biler
  if (nrow(nyeBilerTilSQL) > 0) {
    dbAppendTable(wc, "biler", nyeBilerTilSQL)
  }

  # Opdatér manglende forhandlerreferencer
  for (i in which(!is.na(koersel2$cvr))) {

    dbExecute(
      wc,
      "UPDATE biler
       SET forhandler_id = ?
       WHERE carid = ?
       AND forhandler_id IS NULL",
      params = list(koersel2$cvr[i], koersel2$carid[i])
    )

  }

  # Indsæt nye og ændrede priser
  if (nrow(nyePriser) > 0) {
    dbAppendTable(wc, "prishistorik", nyePriser)
  }

  # Nulstil salgsstatus
  dbExecute(wc, "UPDATE biler SET sold = FALSE")

  # Find biler, der ikke længere annonceres
  solgteBiler <- koersel1$carid[
    !(koersel1$carid %in% koersel2$carid)
  ]

  # Markér bilerne som solgte
  for (id in solgteBiler) {

    dbExecute(
      wc,
      "UPDATE biler SET sold = TRUE WHERE carid = ?",
      params = list(id)
    )

  }

  cat("Biler markeret som solgt:", length(solgteBiler), "\n")

})


# ------------------------------------------------------------
# TRIN 10 - KONTROLLÉR RESULTATET
# ------------------------------------------------------------

query <- "
SELECT
  COUNT(*) AS biler_i_alt,
  SUM(sold = FALSE) AS ikke_solgte,
  SUM(sold = TRUE) AS solgte
FROM biler
"

print(dbGetQuery(wc, query))

query <- "
SELECT COUNT(*) AS prisobservationer
FROM prishistorik
"

print(dbGetQuery(wc, query))

# Luk databaseforbindelsen
dbDisconnect(wc)
