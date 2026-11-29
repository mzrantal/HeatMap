# =============================================================================
# Shiny-sovellus: neljännesvuosikehitys suhteessa vuoden takaiseen (heatmapit)
#
# Aineisto: data/heatmap.csv, jonka R/paivita_data.R tuottaa Tilastokeskuksen
# rajapinnasta ja datakeskusten uutisaineistosta.
# Paikallinen ajo repositorion juuresta: shiny::runApp("app")
# =============================================================================

library(shiny)
library(bslib)
library(ggplot2)

DATA <- read.csv("data/heatmap.csv", encoding = "UTF-8", stringsAsFactors = FALSE)
DATA$ennuste <- as.logical(DATA$ennuste)
# Ennustejakso: enintään kuluva vuosi + 2 vuotta (kaikki vuoden neljännekset)
ENNUSTE_VIIMEINEN_VUOSI <- as.integer(format(Sys.Date(), "%Y")) + 2
DATA <- DATA[as.integer(substr(DATA$neljannes, 1, 4)) <= ENNUSTE_VIIMEINEN_VUOSI, ]
OLETUKSET <- if (file.exists("data/ennusteoletukset.csv"))
  read.csv("data/ennusteoletukset.csv", encoding = "UTF-8", stringsAsFactors = FALSE) else NULL
PAIVITETTY <- if (file.exists("data/paivitetty.txt")) readLines("data/paivitetty.txt", warn = FALSE)[1] else "?"
# Muoto "2026-11-21 16:35 EET" -> "21.11.2026 klo 16.35"
PAIVITETTY_FI <- local({
  m <- regmatches(PAIVITETTY, regexec("^(\\d{4})-(\\d{2})-(\\d{2}) (\\d{2}):(\\d{2})", PAIVITETTY))[[1]]
  if (length(m) == 6) sprintf("%d.%d.%s klo %s.%s", as.integer(m[4]), as.integer(m[3]), m[2], m[5], m[6])
  else PAIVITETTY
})
# Viimeisin toteutunut (ei ennuste) neljännes koko aineistossa
VIIMEISIN_HAVAINTO <- max(DATA$neljannes[!DATA$ennuste & !is.na(DATA$muutos)])

AIHEET <- c(
  "Asuntorakentaminen",
  "Käytettyjen asuntojen kauppa",
  "Muu talorakentaminen",
  "Maa- ja vesirakentaminen",
  "Datakeskusten rakentaminen",
  "T&K-investoinnit",
  "Investoinnit yhteensä"
)
AIHEET <- AIHEET[AIHEET %in% DATA$aihe]

# Yleiskuvan rivit: yksi tai kaksi pääsarjaa kustakin aihealueesta
YLEISKUVA <- list(
  c("Asuntorakentaminen", "Aloitetut asunnot"),
  c("Käytettyjen asuntojen kauppa", "Kaupat (välittäjät): koko maa"),
  c("Käytettyjen asuntojen kauppa", "Hintaindeksi: koko maa"),
  c("Muu talorakentaminen", "Aloitukset, muut kuin asuinrakennukset"),
  c("Maa- ja vesirakentaminen", "Maa- ja vesirakennusinvestoinnit"),
  c("Datakeskusten rakentaminen", "Rakennusaikaiset investoinnit"),
  c("T&K-investoinnit", "Henkiset omaisuustuotteet (T&K, ohjelmistot)"),
  c("Työlliset", "Työlliset: rakentaminen yhteensä (TOL F)"),
  c("Korot", "12 kk euribor"),
  c("Investoinnit yhteensä", "Kiinteän pääoman bruttomuodostus")
)

KUVAUKSET <- list(
  "Asuntorakentaminen" = "Asuntojen rakennusluvat, aloitukset ja valmistumiset (kpl) neljänneksittäin, uudisrakentamisen volyymi-indeksi sekä asuinrakennusinvestointien volyymi. Viimeisellä rivillä 12 kk euribor: muutos edellisestä neljänneksestä prosenttiyksikköinä, nousu punaisella ja lasku sinisellä.",
  "Käytettyjen asuntojen kauppa" = "Vanhojen osakeasuntojen kauppamäärät (kiinteistönvälittäjät ja varainsiirtoverotiedot) sekä hintaindeksi alueittain ja talotyypeittäin. Viimeisellä rivillä 12 kk euribor: muutos edellisestä neljänneksestä prosenttiyksikköinä, nousu punaisella ja lasku sinisellä.",
  "Muu talorakentaminen" = "Muiden kuin asuinrakennusten rakennusluvat, aloitukset ja valmistumiset tilavuutena (m³), uudisrakentamisen volyymi-indeksi ja investoinnit muihin talorakennuksiin. Viimeisellä rivillä 12 kk euribor: muutos edellisestä neljänneksestä prosenttiyksikköinä, nousu punaisella ja lasku sinisellä.",
  "Maa- ja vesirakentaminen" = "Maa- ja vesirakennusinvestointien volyymi (kansantalouden tilinpito) sekä maa- ja vesirakentamisen toimialan (TOL 42) liikevaihto ja myynnin määrä.",
  "Datakeskusten rakentaminen" = "Uutisoidut datakeskushankkeet (Dataikkuna-aineisto) rakennusajan mukaan. Hankkeen investointi jaetaan tasan rakennusajan neljänneksille. Rakentamisen alku ja valmistumisneljännes poimitaan uutisteksteistä (esim. \"rakentaminen alkaa 2027 ensimmäisellä vuosipuoliskolla\", \"valmistuu syksyllä 2026\"); muuten valmistuminen on valmistumisvuoden Q3 ja rakennusaika 6 neljännestä (alle 500 M€) tai 8 neljännestä. Laiteinvestointeja kuvaa Tullin tilasto toimistokoneiden ja atk-laitteiden (SITC 75) sekä atk-laitteiden (SITC 752) tuonnista. Välillisenä mittarina myös teollisuus- ja varastorakennusten aloitukset (Tilastokeskus).",
  "T&K-investoinnit" = "Neljännesvuosittain: investoinnit henkisiin omaisuustuotteisiin (pääosin T&K ja ohjelmistot). Vuosittain: T&K-menot yhteensä, näytetään vuoden neljännellä neljänneksellä.",
  "Investoinnit yhteensä" = "Kiinteän pääoman bruttomuodostus ja sen osat, volyymin muutos vuoden takaisesta (kausitasoitettu ja työpäiväkorjattu sarja, kansantalouden tilinpito)."
)

# Välilehdet, joille lisätään 12 kk euribor -rivi
KORKORIVI_AIHEET <- c("Asuntorakentaminen", "Käytettyjen asuntojen kauppa", "Muu talorakentaminen")

# Rakentamisen työlliset (työvoimatutkimus) välilehdittäin
TYOLLISET_RIVIT <- list(
  "Asuntorakentaminen" = c("Työlliset: talonrakentaminen (TOL 41)",
                           "Työlliset: erikoistunut rakennustoiminta (TOL 43)",
                           "Työlliset: rakentaminen yhteensä (TOL F)"),
  "Muu talorakentaminen" = c("Työlliset: talonrakentaminen (TOL 41)",
                             "Työlliset: erikoistunut rakennustoiminta (TOL 43)",
                             "Työlliset: rakentaminen yhteensä (TOL F)"),
  "Maa- ja vesirakentaminen" = c("Työlliset: maa- ja vesirakentaminen (TOL 42)",
                                 "Työlliset: rakentaminen yhteensä (TOL F)")
)

VARI_NEG <- "#b2182b"
VARI_POS <- "#2166ac"
VARI_KESKI <- "#f7f7f7"
VARI_PUUTTUU <- "#e4e3df"

# -----------------------------------------------------------------------------
# Heatmapin piirto
# -----------------------------------------------------------------------------
# Rivien pystysijainnit. Työpöydällä rivi i (1 = ylin) on kohdassa n - i + 1
# ja nimi akselilla. Mobiilissa (kapea) rivien väliin jätetään tilaa, ja
# sarjan nimi piirretään tekstinä oman rivinsä yläpuolelle.
MOBIILI_VALI <- 1.8
rivin_y <- function(i, n, kapea) if (kapea) (n - i) * MOBIILI_VALI + 1 else n - i + 1

# Palauttaa osoitetun rivin indeksin (1 = ylin) tai NA
osoitettu_rivi <- function(y, n, kapea) {
  i <- if (kapea) n - round((y - 1) / MOBIILI_VALI) else n - round(y) + 1
  if (is.na(i) || i < 1 || i > n || abs(y - rivin_y(i, n, kapea)) > 0.5) NA_integer_ else i
}

# korko_raja: korkojen oma väriasteikko (± prosenttiyksikköä = täysi väri);
# korkorivien muutos skaalataan samalle väriasteikolle kuin muut rivit
heatmap_kuva <- function(d, raja, nayta_arvot, kapea = FALSE, korko_raja = 1) {
  # Korot: nousu on huono asia, joten värit käännetään (nousu punainen, lasku sininen)
  d$vari <- ifelse(d$aihe == "Korot", -d$muutos * raja / korko_raja, d$muutos)
  sarjat <- unique(d$sarja)
  n <- length(sarjat)
  d$ypos <- rivin_y(match(d$sarja, sarjat), n, kapea)
  d$neljannes_f <- factor(d$neljannes, levels = sort(unique(d$neljannes)))
  pyor <- round(d$muutos)
  pyor[!is.na(pyor) & pyor == 0] <- 0   # ei "-0"
  d$teksti <- ifelse(is.na(pyor), "", formatC(pyor, format = "d"))
  # Korot: muutos prosenttiyksikköinä yhdellä desimaalilla
  korko <- !is.na(d$muutos) & d$aihe == "Korot"
  d$teksti[korko] <- formatC(round(d$muutos[korko], 1), format = "f", digits = 1, decimal.mark = ",")
  d$teksti[korko & d$teksti == "-0,0"] <- "0,0"
  d$tumma <- !is.na(d$muutos) & abs(ifelse(d$aihe == "Korot", d$muutos * raja / korko_raja, d$muutos)) > 0.55 * raja & !d$ennuste
  nelj <- levels(d$neljannes_f)
  merkit <- ifelse(substr(nelj, 6, 6) == "1", nelj, substr(nelj, 5, 6))
  y_yla <- rivin_y(1, n, kapea) + if (kapea) 1.25 else 0.5

  ennuste <- d[d$ennuste, ]
  p <- ggplot(d, aes(x = neljannes_f, y = ypos, fill = vari)) +
    geom_tile(aes(alpha = ennuste), height = 1, colour = "white", linewidth = 0.6) +
    scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.5), guide = "none") +
    scale_fill_gradient2(
      low = VARI_NEG, mid = VARI_KESKI, high = VARI_POS, midpoint = 0,
      limits = c(-raja, raja), oob = scales::squish, na.value = VARI_PUUTTUU,
      name = "Muutos vuoden\ntakaisesta, %",
      labels = function(x) ifelse(abs(x) >= raja, paste0(ifelse(x > 0, "≥ ", "≤ "), x), x)
    ) +
    scale_x_discrete(labels = merkit, expand = c(0, 0)) +
    scale_y_continuous(breaks = if (kapea) NULL else rivin_y(seq_len(n), n, FALSE),
                       labels = if (kapea) NULL else sarjat,
                       limits = c(0.5, y_yla), expand = c(0, 0),
                       oob = scales::oob_keep) +   # "ennuste →" akselin yläpuolelle
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = if (kapea) 11 else 13) +
    theme(
      panel.grid = element_blank(),
      axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = if (kapea) 8.5 else 10,
                                 colour = "#52514e"),
      axis.text.y = element_text(size = 12, colour = "#0b0b0b"),
      legend.position = "top",
      legend.justification = "left",
      legend.key.width = unit(if (kapea) 1.3 else 2.2, "cm"),
      legend.key.height = unit(0.35, "cm"),
      legend.title = element_text(size = if (kapea) 8.5 else 10, colour = "#52514e"),
      legend.text = element_text(size = if (kapea) 8 else 10),
      plot.margin = margin(16, 8, 4, 4)
    )
  # Mobiili: sarjan nimi rivin yläpuolelle
  if (kapea) {
    nimet <- data.frame(sarja = sarjat, ypos = rivin_y(seq_len(n), n, TRUE) + 0.56)
    nimet$sarja <- vapply(nimet$sarja, function(t) paste(strwrap(t, 46), collapse = "\n"), "")
    p <- p + geom_text(data = nimet, aes(x = 0.5, y = ypos, label = sarja), inherit.aes = FALSE,
                       hjust = 0, vjust = 0, size = 3.1, lineheight = 0.9, colour = "#0b0b0b")
  }
  # Ennustesolut: vaaleampi väri, katkoviivareunus ja kursivoitu luku
  if (nrow(ennuste)) {
    p <- p + geom_tile(data = ennuste, fill = NA, colour = "#8a8984",
                       linewidth = 0.35, linetype = "22", width = 0.86, height = 0.8)
    # Katkoviiva kunkin sarjan omaan ennusteen alkuun (sarjojen viimeisin
    # havainto vaihtelee), viiva rivin korkeudelta
    rajat <- aggregate(neljannes ~ sarja, data = ennuste, FUN = min)
    rajat$x <- match(rajat$neljannes, nelj) - 0.5
    rajat$y <- d$ypos[match(rajat$sarja, d$sarja)]
    p <- p + geom_segment(data = rajat, aes(x = x, xend = x, y = y - 0.5, yend = y + 0.5),
                          inherit.aes = FALSE, colour = "#52514e", linewidth = 0.6,
                          linetype = "dashed")
    # "ennuste →" ylimmän ennusterivin rajan kohdalle
    ylin <- rajat[which.max(rajat$y), ]
    p <- p + annotate("text", x = ylin$x + 0.1, y = y_yla + 0.12, label = "ennuste →",
                      hjust = 0, vjust = 0, size = if (kapea) 2.8 else 3.2, colour = "#52514e") +
      coord_cartesian(clip = "off")
  }
  if (nayta_arvot) {
    koko <- if (kapea) 2.5 else if (length(nelj) > 32) 2.2 else 3   # pitkillä aikaväleillä pienempi teksti
    p <- p + geom_text(aes(label = teksti, colour = tumma,
                           fontface = ifelse(ennuste, "italic", "plain")),
                       size = koko, show.legend = FALSE) +
      scale_colour_manual(values = c(`FALSE` = "#0b0b0b", `TRUE` = "white"))
  }
  p
}

kuvan_korkeus <- function(n_rivit, kapea = FALSE) if (kapea) 120 + 52 * n_rivit else 110 + 38 * n_rivit

# Mobiilinäkymä: näytön leveys alle tämän (px)
KAPEA_RAJA <- 768
# Mobiilissa solun vähimmäisleveys (px). Jos valittu aikaväli ei mahdu,
# näytetään niin monta neljännestä kuin mahtuu, painottaen viimeisimpiä
# toteutuneita tietoja ja lähivuosien ennustetta.
SOLU_MIN <- 26

# -----------------------------------------------------------------------------
# Käyttöliittymä
# -----------------------------------------------------------------------------
heatmap_paneeli <- function(id, otsikko, kuvaus) {
  nav_panel(
    otsikko,
    card(
      card_header(otsikko),
      p(class = "text-body-secondary small mb-2", kuvaus),
      uiOutput(paste0("kuva_", id)),
      uiOutput(paste0("info_", id))
    )
  )
}

paneelit <- c(
  list(heatmap_paneeli("yleis", "Yleiskuva",
                       "Kunkin aihealueen pääsarja. Solu = neljänneksen muutos (%) samasta neljänneksestä vuotta aiemmin. 12 kk euriborin solu on muutos edellisestä neljänneksestä prosenttiyksikköinä, ja sillä on oma väriasteikko (sivuvalikko, oletus ± 0,5 %-yks. = täysi väri). Euriborin värit ovat käänteiset: koron nousu näkyy punaisena ja lasku sinisenä.")),
  lapply(seq_along(AIHEET), function(i) heatmap_paneeli(i, AIHEET[i], KUVAUKSET[[AIHEET[i]]])),
  list(nav_panel("Lähteet ja menetelmät", card(
    card_header("Sarjat, lähteet ja menetelmät"),
    div(class = "taulukko-vieritys", tableOutput("lahteet")),
    p(class = "small text-body-secondary",
      "Tilastokeskuksen aineistot haetaan StatFin-tietokannan PxWeb-rajapinnasta. ",
      "Kuukausisarjat summataan (määrät) tai keskiarvoistetaan (indeksit) neljänneksiksi; ",
      "vain täydet neljännekset ovat mukana. Kansantalouden tilinpidon ja rakentamisen ",
      "liikevaihtokuvaajan sarjoissa käytetään Tilastokeskuksen julkaisemaa vuosimuutosta. ",
      "Viimeisimmät tiedot ovat ennakollisia ja voivat tarkentua."),
    h6("Ennusteet", class = "mt-3"),
    p(class = "small text-body-secondary",
      paste0("Ennusteet ulottuvat kuluvan vuoden + 2 vuoden loppuun (", ENNUSTE_VIIMEINEN_VUOSI, "Q4). "), "Jos sarjalle on julkaistu vuosiennuste (taulukko alla), ",
      "vuoden jäljellä olevat neljännekset asetetaan niin, että koko vuoden muutos vastaa ennustetta. ",
      "Muina vuosina vuosimuutos palautuu tilastollisesti edellisestä neljänneksestä kohti sarjan pitkän aikavälin ",
      "mediaania (2015 alkaen, rajattu välille −3…+5 %): poikkeamasta säilyy 80 % neljänneksessä. ",
      "Datakeskusten ennuste on uutisoitu hankeputki ilmoitettujen valmistumisvuosien mukaan; hankkeet ilman ",
      "valmistumisvuotta eivät ole mukana."),
    div(class = "taulukko-vieritys", tableOutput("oletukset")),
    p(class = "small text-body-secondary",
      "Datakeskusten uutisaineisto on Dataikkuna-hankeluettelosta (uutisointien perusteella koottu). ",
      "Hankkeen rakennusaika päätellään uutisteksteistä (rakentamisen alku, valmistumisen neljännes) tai oletuksista, ",
      "ja investointi jaetaan tasan rakennusajan neljänneksille. Kapasiteetti ja hankemäärä ovat rakenteilla olevien ",
      "hankkeiden kanta. Hankkeet ilman valmistumisvuotta ja keskeytetyt hankkeet eivät ole mukana. ",
      "Hankekohtainen ajoitus: data/datakeskushankkeiden_ajoitus.csv. ",
      "Puuttuvat summat (0 M€) eivät ole mukana summissa.")
  )))
)

ui <- page_sidebar(
  title = "Investointien ja rakentamisen neljännesvuosikehitys",
  theme = bs_theme(version = 5, primary = VARI_POS, base_font = font_collection(
    "system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif")),
  fillable = FALSE,
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$style(HTML("
      .heatmap-vieritys { overflow-x: auto; -webkit-overflow-scrolling: touch; }
      .taulukko-vieritys { overflow-x: auto; }
      @media (max-width: 767.98px) {
        .bslib-page-title, .navbar-brand { font-size: 1.05rem; white-space: normal; }
        .nav-underline, .nav-tabs { flex-wrap: nowrap; overflow-x: auto; overflow-y: hidden;
                                    scrollbar-width: none; }
        .nav-underline .nav-link, .nav-tabs .nav-link { white-space: nowrap; font-size: 0.9rem; }
        .card-body { padding: 0.6rem; }
        .main { padding: 0.5rem !important; }
        .taulukko-vieritys table { font-size: 0.8rem; }
        .paivitysrivi { padding-left: 2.2rem; }   /* sivuvalikon avausnuolen tila */
      }
    ")),
    # Ilmoittaa näytön leveyden palvelimelle (mobiilinäkymä)
    tags$script(HTML("
      (function() {
        // Lähetetään vain, kun leveys muuttuu: mobiilin osoiterivin piiloutuminen
        // ja sisällön korkeuden muutokset eivät saa piirtää kuvaa uudelleen
        var edellinen = null;
        function leveys() {
          var w = window.innerWidth;
          if (w === edellinen || !(window.Shiny && Shiny.setInputValue)) return;
          edellinen = w;
          Shiny.setInputValue('leveys', w);
        }
        var ajastin;
        window.addEventListener('resize', function() { clearTimeout(ajastin); ajastin = setTimeout(leveys, 300); });
        $(document).on('shiny:connected', leveys);
      })();
    "))
  ),
  sidebar = sidebar(
    open = "desktop",   # auki työpöydällä, suljettu mobiilissa
    width = 280,
    sliderInput("vuodet", "Aikaväli", min = as.integer(substr(min(DATA$neljannes), 1, 4)),
                max = as.integer(substr(max(DATA$neljannes), 1, 4)),
                value = c(max(as.integer(format(Sys.Date(), "%Y")) - 3,   # oletus: kuluva vuosi - 3, alkaen Q1:stä
                              as.integer(substr(min(DATA$neljannes), 1, 4))),
                          as.integer(format(Sys.Date(), "%Y"))),   # ennusteet piilossa oletuksena
                step = 1, sep = ""),
    sliderInput("raja", "Väriasteikon raja (± %)", min = 5, max = 100, value = 25, step = 5),
    sliderInput("korkoraja", "Euriborin väriasteikko (± %-yks.)", min = 0.1, max = 2, value = 0.5, step = 0.1),
    checkboxInput("arvot", "Näytä luvut soluissa", value = TRUE),
    checkboxInput("ennusteet", paste0("Näytä ennusteet (", ENNUSTE_VIIMEINEN_VUOSI, " loppuun)"), value = FALSE),
    hr(),
    p(class = "small text-body-secondary",
      span(style = paste0("color:", VARI_POS, ";font-weight:600"), "Sininen"), " = kasvua, ",
      span(style = paste0("color:", VARI_NEG, ";font-weight:600"), "punainen"), " = laskua vuoden takaisesta. ",
      "Harmaa = ei tietoa. Vaaleat, katkoviivalla reunustetut solut ovat ennustetta. ",
      "Euriborissa värit toisin päin: koron nousu punainen, lasku sininen."),
    p(class = "small text-body-secondary",
      "Vie hiiri solun päälle tai napauta solua nähdäksesi tarkat luvut."),
    p(class = "small text-body-secondary", paste("Aineisto päivitetty", PAIVITETTY_FI))
  ),
  div(class = "paivitysrivi small text-body-secondary mb-2",
      strong("Aineisto päivitetty ", PAIVITETTY_FI), " · uusin toteutunut tieto ",
      VIIMEISIN_HAVAINTO, " · päivittyy arkisin noin klo 8.30"),
  do.call(navset_card_underline, c(list(id = "valilehti"), paneelit))
)

# -----------------------------------------------------------------------------
# Palvelin
# -----------------------------------------------------------------------------
server <- function(input, output, session) {

  kapea <- reactive(isTRUE(input$leveys < KAPEA_RAJA))

  # Kun ennusteet otetaan näkyviin, aikaväli ulottuu ennusteen loppuun;
  # kun ne piilotetaan, aikaväli päättyy kuluvaan vuoteen
  observeEvent(input$ennusteet, {
    loppu <- if (isTRUE(input$ennusteet)) ENNUSTE_VIIMEINEN_VUOSI else as.integer(format(Sys.Date(), "%Y"))
    updateSliderInput(session, "vuodet", value = c(input$vuodet[1], loppu))
  }, ignoreInit = TRUE)

  # Mobiilissa näytettävä neljännesikkuna
  mobiili_ikkuna <- function(d) {
    nelj <- sort(unique(d$neljannes))
    mahtuu <- max(6, floor((input$leveys - 40) / SOLU_MIN))
    if (length(nelj) <= mahtuu) return(d)
    # loppu: viimeisin toteutunut neljännes + 4 ennusteneljännestä,
    # enintään valitun välin loppu
    toteutunut <- d$neljannes[!d$ennuste & !is.na(d$muutos)]
    viimeisin <- if (length(toteutunut)) match(max(toteutunut), nelj) else NA
    loppu_i <- if (!is.na(viimeisin)) min(length(nelj), viimeisin + 4) else length(nelj)
    alku_i <- max(1, loppu_i - mahtuu + 1)
    loppu_i <- min(length(nelj), alku_i + mahtuu - 1)
    d[d$neljannes %in% nelj[alku_i:loppu_i], ]
  }

  naytettava <- function(id) {
    d <- aiheen_data(id)
    if (kapea() && nrow(d)) mobiili_ikkuna(d) else d
  }

  rajattu <- reactive({
    v <- input$vuodet
    d <- DATA[as.integer(substr(DATA$neljannes, 1, 4)) >= v[1] &
                as.integer(substr(DATA$neljannes, 1, 4)) <= v[2], ]
    if (!isTRUE(input$ennusteet)) d <- d[!d$ennuste, ]
    d
  })

  aiheen_data <- function(id) {
    d <- rajattu()
    if (id == "yleis") {
      osat <- lapply(YLEISKUVA, function(x) {
        o <- d[d$aihe == x[1] & d$sarja == x[2], ]
        if (nrow(o)) o$sarja <- if (x[2] %in% c("Aloitetut asunnot", "Rakennusaikaiset investoinnit"))
          paste0(x[1], ": ", tolower(x[2])) else x[2]
        o
      })
      d <- do.call(rbind, osat)
      d$jarjestys <- match(d$sarja, unique(d$sarja))
    } else {
      aihe <- AIHEET[as.integer(id)]
      kaikki <- d
      d <- d[d$aihe == aihe, ]
      # Valituille välilehdille lisätään 12 kk euribor viimeiseksi riviksi
      # Rakentamisen välilehdille työlliset ennen euribor-riviä
      if (!is.null(TYOLLISET_RIVIT[[aihe]]) && nrow(d)) {
        nimet <- TYOLLISET_RIVIT[[aihe]]
        ty <- kaikki[kaikki$aihe == "Työlliset" & kaikki$sarja %in% nimet, ]
        if (nrow(ty)) {
          ty$jarjestys <- max(d$jarjestys) + match(ty$sarja, nimet)
          d <- rbind(d, ty)
        }
      }
      if (aihe %in% KORKORIVI_AIHEET) {
        korko <- kaikki[kaikki$aihe == "Korot" & kaikki$sarja == "12 kk euribor", ]
        if (nrow(korko) && nrow(d)) {
          korko$jarjestys <- max(d$jarjestys) + 1
          d <- rbind(d, korko)
        }
      }
    }
    d[order(d$jarjestys, d$neljannes), ]
  }

  piirra <- function(id) {
    output[[paste0("kuva_", id)]] <- renderUI({
      d <- naytettava(id)
      k <- kapea()
      kaikki_nelj <- length(unique(aiheen_data(id)$neljannes))
      huom <- if (k && length(unique(d$neljannes)) < kaikki_nelj)
        p(class = "small text-body-secondary mb-1",
          sprintf("Näytetään %s–%s. Muuta aikaväliä valikosta (‹ vasemmalla ylhäällä).",
                  min(d$neljannes), max(d$neljannes)))
      tagList(huom, div(class = "heatmap-vieritys",
          plotOutput(paste0("plot_", id), width = "100%",
                     height = paste0(kuvan_korkeus(length(unique(d$sarja)), k), "px"),
                     hover = hoverOpts(paste0("hover_", id), delay = 80, delayType = "throttle"),
                     click = clickOpts(paste0("click_", id)))))
    })
    output[[paste0("plot_", id)]] <- renderPlot({
      d <- naytettava(id)
      validate(need(nrow(d) > 0, "Ei tietoja valitulla aikavälillä."))
      heatmap_kuva(d, input$raja, input$arvot, kapea(), input$korkoraja)
    }, res = 96)
    output[[paste0("info_", id)]] <- renderUI({
      # Hiiri (työpöytä) tai napautus (mobiili)
      h <- input[[paste0("hover_", id)]]
      if (is.null(h)) h <- input[[paste0("click_", id)]]
      d <- naytettava(id)
      teksti <- "Vie hiiri solun päälle tai napauta solua."
      if (!is.null(h) && nrow(d)) {
        nelj <- sort(unique(d$neljannes))
        sarjat <- unique(d$sarja)
        xi <- round(h$x)
        yi <- osoitettu_rivi(h$y, length(sarjat), kapea())
        if (xi >= 1 && xi <= length(nelj) && !is.na(yi)) {
          rivi <- d[d$sarja == sarjat[yi] & d$neljannes == nelj[xi], ]
          if (nrow(rivi)) {
            muutos <- if (is.na(rivi$muutos)) "ei tietoa" else
              paste0(formatC(rivi$muutos, format = "f", digits = if (rivi$aihe == "Korot") 2 else 1,
                             decimal.mark = ","), if (rivi$aihe == "Korot") " %-yks." else " %")
            arvo <- if (is.na(rivi$arvo)) "–" else
              formatC(rivi$arvo, format = "f", digits = if (abs(rivi$arvo) < 1000) 1 else 0,
                      big.mark = " ", decimal.mark = ",")
            ennusteteksti <- if (isTRUE(rivi$ennuste))
              sprintf("<br><b>Ennuste</b>: %s", htmltools::htmlEscape(rivi$ennusteen_lahde)) else ""
            vertailu <- if (rivi$aihe == "Korot") "muutos edellisestä neljänneksestä" else "muutos vuoden takaisesta"
            teksti <- HTML(sprintf("<b>%s, %s</b>: %s %s &nbsp;·&nbsp; taso %s %s &nbsp;·&nbsp; <span class='text-body-secondary'>%s; %s</span>%s",
                                   htmltools::htmlEscape(rivi$sarja), rivi$neljannes, vertailu, muutos, arvo,
                                   htmltools::htmlEscape(rivi$yksikko),
                                   htmltools::htmlEscape(rivi$lahde), htmltools::htmlEscape(rivi$menetelma),
                                   ennusteteksti))
          }
        }
      }
      div(class = "small mt-2", style = "min-height:4em", teksti)
    })
  }

  piirra("yleis")
  for (i in seq_along(AIHEET)) local({ ii <- as.character(i); piirra(ii) })

  output$lahteet <- renderTable({
    s <- unique(DATA[, c("aihe", "sarja", "yksikko", "lahde", "menetelma")])
    tot <- !is.na(DATA$muutos) & !DATA$ennuste
    viim <- tapply(DATA$neljannes[tot], paste(DATA$aihe, DATA$sarja)[tot], max)
    s$viimeisin <- viim[paste(s$aihe, s$sarja)]
    names(s) <- c("Aihealue", "Sarja", "Yksikkö", "Lähde", "Vertailu", "Viimeisin toteutunut")
    s
  }, striped = TRUE, spacing = "s", width = "100%")

  output$oletukset <- renderTable({
    validate(need(!is.null(OLETUKSET), "Ennusteoletuksia ei löydy."))
    o <- OLETUKSET[, c("aihe", "sarja_regex", "vuosi", "muutos_pct", "lahde", "julkaistu")]
    o$sarja_regex <- gsub("\\^|\\$|\\\\", "", o$sarja_regex)
    o$sarja_regex[o$sarja_regex == "."] <- "kaikki sarjat"
    o$vuosi <- as.character(o$vuosi)
    names(o) <- c("Aihealue", "Sarjat", "Vuosi", "Muutos, %", "Lähde", "Julkaistu")
    o
  }, striped = TRUE, spacing = "s", width = "100%")
}

shinyApp(ui, server)
