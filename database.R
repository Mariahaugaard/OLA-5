# ------------------------------------------------------------
# TRIN 1 - INDLÆS DEN SIMULEREDE KØRSEL
# ------------------------------------------------------------

# TRIN 1 - INDLÆS DEN SIMULEREDE KØRSEL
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


koersel2 <- readRDS("OLA4_Tesla_Bilbasen_ENKEL.rds")

# Brug de priser, vi har ændret i den nye fil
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
# TRIN 2 - HENT DEN FØRSTE KØRSEL FRA DATABASEN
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
# TRIN 4 - FIND BILER MED ÆNDRET PRIS
# ------------------------------------------------------------

# TRIN 4 - KLARGOER ALLE PRISOBSERVATIONER

nyePriser <- koersel2[c(
  "carid",
  "scrapedate",
  "pris_dkk"
)]

print(nrow(nyePriser))

# Hent allerede registrerede bil-ID'er for samme tidspunkt
eksisterendePriser <- dbGetQuery(
  wc,
  "SELECT carid FROM prishistorik WHERE scrapedate = ?",
  params = list(format(
    koersel2$scrapedate[1],
    "%Y-%m-%d %H:%M:%S",
    tz = "UTC"
  ))
)

# Fjern allerede registrerede observationer
nyePriser <- nyePriser[
  !(nyePriser$carid %in% eksisterendePriser$carid),
]

# ------------------------------------------------------------
# TRIN 8 - KLARGØR NYE BILER OG PRISOBSERVATIONER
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
# Hvis noget fejler, bliver ændringerne i denne blok rullet tilbage.
dbWithTransaction(wc, {

  # Indsaet nye forhandlere
  if (nrow(nyeForhandlere) > 0) {
    dbAppendTable(wc, "forhandlere", nyeForhandlere)
  }

  # Indsaet nye biler
  if (nrow(nyeBilerTilSQL) > 0) {
    dbAppendTable(wc, "biler", nyeBilerTilSQL)
  }

  # Indsaet alle prisobservationer
  if (nrow(nyePriser) > 0) {
    dbAppendTable(wc, "prishistorik", nyePriser)
  }

})

# ------------------------------------------------------------
# TRIN 10 - KONTROLLÉR RESULTATET
# ------------------------------------------------------------

query <- "
select
  count(*) as biler_i_alt,
  sum(sold = false) as ikke_solgte,
  sum(sold = true) as solgte
from biler
"

print(dbGetQuery(wc, query))

query <- "
select count(*) as prisobservationer
from prishistorik
"

print(dbGetQuery(wc, query))

# Luk databaseforbindelsen
dbDisconnect(wc)
