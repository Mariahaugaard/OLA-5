# ============================================================
# OLA 4 - OPGAVE 1.1
# ============================================================
# Mest muligt Base R. chromote og rvest er kun til HTML.
# Kør kun automatisk indsamling, hvis I har tilladelse.
# Start med 1 søgeresultatside og 3 bilannoncer.


# ------------------------------------------------------------
# TRIN 1 - PAKKER
# ------------------------------------------------------------
# install.packages("chromote")  # Kun første gang
# install.packages("rvest")     # Kun første gang
library(chromote)
library(rvest)


# ------------------------------------------------------------
# TRIN 2 - INDSTILLINGER
# ------------------------------------------------------------

baseurl <- paste0(
  "https://www.bilbasen.dk/brugt/bil/peugeot/208",
  "?fuel=1&includeengroscvr=true&includeleasing=false"
)

fil <- "Peugeot_208_Bilbasen.rds"

# Start med en tom dataframe ved hver kørsel
biler <- data.frame()

# Registrer kørselstidspunkt
koerselstid <- Sys.time()

# Start browser
b <- ChromoteSession$new()

# Maksimal ventetid på svar fra Chrome
b$default_timeout <- 60


# ------------------------------------------------------------
# TRIN 3 - HENT BILER FRA SØGERESULTATER
# ------------------------------------------------------------

i <- 1

while (TRUE) {

  nye_biler <- tryCatch({

    # Lav sidens adresse
    url <- paste0(baseurl, "&page=", i)

    # Åbn siden og hent HTML
    b$Page$navigate(url = url)

    Sys.sleep(10)

    html <- b$Runtime$evaluate(
      "document.documentElement.outerHTML",
      returnByValue = TRUE
    )$result$value

    side <- read_html(html)

    # Find det samlede antal søgeresultatsider
    sidetekst <- html_text2(side)

    fund <- regexpr("Side [0-9]+ af [0-9]+", sidetekst)

    if (fund[1] == -1) {
      stop("Kunne ikke finde antal søgeresultatsider")
    }

    sidetal <- regmatches(sidetekst, fund)

    antal_sider <- as.integer(sub(".* af ", "", sidetal))

    # Stop, hvis sidste side er passeret
    if (i > antal_sider) {
      cat("Alle søgeresultatsider gennemgået\n")
      break
    }

    # Kontrollér aktuelt sidetal
    aktuel_side <- as.integer(
      sub(" af .*", "", sub("Side ", "", sidetal))
    )

    if (aktuel_side != i) {
      stop("Forkert søgeresultatside indlæst")
    }

    # Find alle bilannoncer på denne side
    annoncer <- html_elements(
      side, "article[data-e2e='search-result-card']"
    )

    # Stop ved en uventet indlæsningsfejl
    if (length(annoncer) == 0) {
      stop("Ingen bilannoncer fundet")
    }


# --------------------------------------------------------
# TRIN 4 - ID OG LINK
# --------------------------------------------------------
    link <- html_attr(
      html_element(annoncer, "a[data-e2e='search-result-link']"),
      "href"
    )
    
    # Gør relative links til hele links
    er_relativ <- !is.na(link) & startsWith(link, "/")
    link[er_relativ] <- paste0(
      "https://www.bilbasen.dk", link[er_relativ]
    )
    
    # Bil-ID står til sidst i linket
    carid <- sub(".*/", "", sub("\\?.*$", "", link))
    carid[!grepl("^[0-9]+$", carid)] <- NA_character_
    
# --------------------------------------------------------
# TRIN 5 - MÆRKE OG MODEL
# --------------------------------------------------------
model_tekst <- html_text2(
  html_element(annoncer, "div[class*='Listing_makeModel__']")
)

# Første linje indeholder typisk f.eks. "Peugeot 208"
model <- trimws(sub("\\n.*$", "", model_tekst))    
    
# --------------------------------------------------------
# TRIN 6 - PRIS
# --------------------------------------------------------
    pris_tekst <- html_text2(
      html_element(annoncer, "div[class*='Listing_price__'] h3")
    )
    
    # "249.900 kr." bliver til tallet 249900
    pris <- as.numeric(gsub("[^0-9]", "", pris_tekst))
    
    
# --------------------------------------------------------
# TRIN 7 - REGISTRERING OG KILOMETER
# --------------------------------------------------------
    detaljer <- html_text2(
      html_element(annoncer, "div[class*='Listing_details__']")
    )
    
    detaljer <- gsub("[\r\n]+", " ", detaljer)
    
    # Find dato, f.eks. "9/2022"
    reg_dato <- sub(
      ".*?([0-9]{1,2}/[12][0-9]{3}).*", "\\1",
      detaljer, perl = TRUE
    )
    
    har_dato <- grepl("[0-9]{1,2}/[12][0-9]{3}", detaljer)
    reg_dato[!har_dato] <- NA_character_
    
    # Find kilometer, f.eks. "67.000 km"
    km_tekst <- sub(
      ".*?([0-9][0-9.]*[[:space:]]*km\\b).*", "\\1",
      detaljer, perl = TRUE
    )
    
    har_km <- grepl(
      "[0-9][0-9.]*[[:space:]]*km\\b", detaljer, perl = TRUE
    )
    km_tekst[!har_km] <- NA_character_
    
    km <- as.numeric(gsub("[^0-9]", "", km_tekst))
    
    
 # --------------------------------------------------------
 # TRIN 8 - PLACERING PÅ SØGERESULTATSIDEN
 # --------------------------------------------------------
 # OBS: Siden viser ofte by/område, ikke fuld adresse.
    adresse <- html_text2(
      html_element(annoncer, "div[class*='Listing_location__']")
    )
    
    
# --------------------------------------------------------
# TRIN 9 - SAML SIDENS BILER
# --------------------------------------------------------

    data.frame(
      carid = carid,
      maerke = "Peugeot",
      model = model,
      pris = pris,
      valuta = "DKK",
      reg_dato = reg_dato,
      km = km,
      adresse = adresse,
      forhandler = NA_character_,
      cvr = NA_character_,
      link = link,
      kontrolleret = FALSE,
      scrapedate = koerselstid,
      stringsAsFactors = FALSE
    )

  }, error = function(e) {

    stop("Fejl på side ", i, ": ", conditionMessage(e))

  })

  # Fjern biler med manglende ID
  nye_biler <- nye_biler[!is.na(nye_biler$carid), ]

  # Stop ved manglende gyldige bil-ID'er
  if (nrow(nye_biler) == 0) {
    stop("Ingen gyldige bil-ID'er fundet")
  }

  # Fjern biler, der allerede er indsamlet
  nye_biler <- nye_biler[
    !(nye_biler$carid %in% biler$carid), ]

  # Stop, hvis der ikke findes flere nye biler
  if (nrow(nye_biler) == 0) break

  # Tilføj sidens biler
  biler <- rbind(biler, nye_biler)

  # Fjern dubletter
  biler <- biler[!duplicated(biler$carid), ]

  rownames(biler) <- NULL

  # Gem efter hver side
  saveRDS(biler, fil)

  cat("Side", i, "-", nrow(nye_biler), "nye biler\n")

  Sys.sleep(2)

  # Fortsæt til næste side
  i <- i + 1

}

if (nrow(biler) == 0) stop("Ingen biler blev gemt")


# --------------------------------------------------------
# TRIN 10 - HENT FORHANDLEROPLYSNINGER
# --------------------------------------------------------

antal_detaljer <- nrow(biler)

for (i in seq_len(antal_detaljer)) {

  if (isTRUE(biler$kontrolleret[i])) next

  resultat <- tryCatch({

    b$Page$navigate(url = biler$link[i])

    Sys.sleep(10)

    html <- b$Runtime$evaluate(
      "document.documentElement.outerHTML",
      returnByValue = TRUE
    )$result$value

    side <- read_html(html)

    # Området med forhandleroplysninger
    boks <- html_element(
      side, "[data-e2e='vip-section-dealer-info']"
    )

    if (inherits(boks, "xml_missing")) {

      # Kan være privat sælger eller manglende oplysninger
      list(fornavn = NA_character_, cvrnr = NA_character_)

    } else {

      # Find forhandlernavn (h2)
      navn <- html_text2(html_element(boks, "h2"))

      if (is.na(navn) || !nzchar(trimws(navn))) {
        navn <- NA_character_
      }

      # Find CVR-nummer
      tekst <- html_text2(boks)

      fund <- regexpr(
        "CVR[[:space:]-]*(nr\\.?|nummer)?[[:space:]:.]*[0-9]{8}\\b",
        tekst, perl = TRUE, ignore.case = TRUE
      )

      cvrnr <- NA_character_

      if (fund[1] > 0) {
        cvrnr <- gsub("[^0-9]", "", regmatches(tekst, fund))
      }

      list(fornavn = navn, cvrnr = cvrnr)

    }

  }, error = function(e) {

    cat("Fejl ved bil", i, ":", conditionMessage(e), "\n")

    NULL

  })

  if (!is.null(resultat)) {

    biler$forhandler[i] <- resultat$fornavn
    biler$cvr[i] <- resultat$cvrnr
    biler$kontrolleret[i] <- TRUE

    cat("Bil", i, "-", biler$forhandler[i],
        "- CVR:", biler$cvr[i], "\n")

  }

  # Gem efter hver bil, så intet går tabt
  saveRDS(biler, fil)

  Sys.sleep(2)

  # Genstart Chrome efter hver 30. bil
  if (i %% 30 == 0 && i < antal_detaljer) {

    try(b$parent$close(), silent = TRUE)

    b <- ChromoteSession$new()
    b$default_timeout <- 60

    cat("Chrome genstartet efter bil", i, "\n")

  }

}


# ------------------------------------------------------------
# TRIN 11 - KONTROLLÉR RESULTATET
# ------------------------------------------------------------

cat("Antal Peugeot 208:", nrow(biler), "\n")

cat("Forhandlere fundet:", sum(!is.na(biler$forhandler)), "\n")

cat("CVR-numre fundet:", sum(!is.na(biler$cvr)), "\n")

colSums(is.na(biler))

head(biler)


# ------------------------------------------------------------
# TRIN 12 - GEM SOM CSV OG RDS
# ------------------------------------------------------------

write.csv2(biler, "Peugeot_208_Bilbasen.csv", row.names = FALSE)

saveRDS(biler, fil)

# Næste gang du åbner RStudio, skal du kun skrive:
# biler <- readRDS("Peugeot_208_Bilbasen.rds")
# View(biler)
