###############################################################################
# Simulatie fictieve dataset: middelengebruik onder uitgaanders (16-35 jaar)
#
# Doel: oefendataset voor een introductiecursus statistiek & methoden
#       (criminologie). Alle respondenten en waarnemingen zijn VERZONNEN.
#
# BRON VAN DE PARAMETERS
# -----------------------
# Prevalenties, man/vrouw-verschillen, leeftijdsverschillen, verschillen naar
# opleidingsniveau en gebruiksfrequentie zijn overgenomen uit:
#   Trimbos-instituut (2024). Het Grote Uitgaansonderzoek 2023 (AF2122).
#   - Tabel 4.1  : ooit- en laatste-jaar-gebruik per middel
#   - Tabel C.1  : laatste-jaar-gebruik naar geslacht, leeftijd en opleiding
#   - Figuur 5.1 : frequentie van gebruik onder laatste-jaar-gebruikers
#   - Par. 3.1   : demografie van de (gewogen) steekproef
#
# BELANGRIJKE KANTTEKENING VOOR DE COLLEGEZAAL
# -----------------------------------------------------------------------------
# Het rapport gaat over UITGAANDERS (bezoekers van feesten/festivals/clubs),
# een sterke risicogroep. De prevalenties liggen daardoor veel hoger dan in
# de algemene jongerenpopulatie (bijv. 46,9% laatste-jaar-cannabisgebruik,
# tegen ~15-20% in schoolonderzoeken onder de algemene bevolking). Deze
# dataset simuleert dus een "uitgaanders-achtige" steekproef, geen
# representatieve steekproef van alle Nederlandse jongeren. Vertel dit
# uw studenten erbij.
#
# De leeftijd in deze dataset is bewust beperkt tot 16 t/m 35 jaar, exact het
# bereik dat het rapport zelf bestrijkt (par. 3.1). Een eerdere versie
# extrapoleerde de leeftijdscurve tot 15-45 jaar, maar dat vereiste aannames
# buiten het bereik van de brondata. Door de leeftijd bij 16-35 jaar te
# houden, zijn alle leeftijdseffecten in deze dataset direct terug te voeren
# op rapportcijfers (Tabel C.1), zonder extrapolatie.
#
# INGEBOUWDE SAMENHANGEN
# -----------------------------------------------------------------------------
#   1. Mannen gebruiken vaker dan vrouwen, met uitzondering van vapen (waar
#      vrouwen net iets vaker gebruiken dan mannen) - conform het rapport.
#   2. Middelen clusteren: alcohol/tabak/vapen/cannabis vormen een cluster
#      van meer "alledaagse" middelen; XTC/cocaine/3-MMC een cluster van
#      klassieke uitgaansdrugs. Binnen een cluster is de samenhang sterker
#      dan tussen clusters (vgl. het 'common liability'-model van
#      polydruggebruik, Vanyukov et al., 2003).
#   3. Leeftijd: cannabis/vapen pieken relatief vroeg, XTC/cocaine/3-MMC
#      pieken juist rond de 25-30 jaar (precies zoals in het rapport).
#   4. Opleiding: tegenovergesteld patroon voor XTC (hoger bij hbo/wo) versus
#      cannabis/cocaine/3-MMC (hoger bij lager opgeleiden) - conform rapport.
#   5. Logische trechter: frequentie laatste jaar is alleen ingevuld bij
#      laatste-jaar-gebruik; laatste-jaar-gebruik alleen bij ooit-gebruik.
###############################################################################


## 0. Voorbereiding -----------------------------------------------------------

set.seed(2026)
n <- 350


## 1. Hulpfuncties -------------------------------------------------------------

# Percentage (0-100) naar log-odds
naar_logit <- function(pct) log(pct / (100 - pct))

# Effect van leeftijd op de log-odds, geschat via een natuurlijke spline door
# controlepunten (leeftijd, percentage). Zo volgt de curve de rapportcijfers
# exact op de vier leeftijdscategorieen uit Tabel C.1 (16-35 jaar) en
# interpoleert hij soepel tussen de categorieen in.
maak_leeftijdseffect <- function(leeftijd, ctrl_leeftijd, ctrl_pct) {
  f <- splinefun(ctrl_leeftijd, naar_logit(ctrl_pct), method = "natural")
  f(leeftijd)
}

# Vindt het intercept waarvoor het gemiddelde voorspelde percentage in de
# steekproef gelijk is aan het doelpercentage uit het rapport. Zo houden we
# de relatieve (log-odds-)effecten van geslacht/leeftijd/opleiding aan uit
# het rapport, maar kalibreren we het niveau op de gerapporteerde prevalentie.
kalibreer_intercept <- function(doel_pct, effecten) {
  doel <- doel_pct / 100
  doelfunctie <- function(intercept) mean(plogis(intercept + effecten)) - doel
  uniroot(doelfunctie, interval = c(-15, 15))$root
}

# Trekt een 0/1-variabele op basis van een kans, met optioneel een filter
# (bijv. "laatste jaar" kan alleen 1 zijn als "ooit" al 1 is).
trek_binair <- function(kans, filter = NULL) {
  uitkomst <- rbinom(length(kans), size = 1, prob = kans)
  if (!is.null(filter)) uitkomst <- uitkomst * filter
  uitkomst
}

# Wijst frequentiecategorieen toe aan gebruikers, op basis van hun rang op
# een latente continue score (z). Door de rangorde te gebruiken (in plaats
# van vaste afkapwaarden) komt de gerealiseerde verdeling nagenoeg exact
# overeen met de doelpercentages uit Figuur 5.1, terwijl mensen met een
# hogere onderliggende gebruiksgeneigdheid systematisch vaker in de zwaardere
# categorieen vallen.
trek_frequentie <- function(z, percentages, labels) {
  rangpercentiel <- (rank(z, ties.method = "random") - 0.5) / length(z)
  grens <- cumsum(percentages) / 100
  index <- findInterval(rangpercentiel, grens) + 1
  index <- pmin(index, length(labels))
  factor(labels[index], levels = labels, ordered = TRUE)
}


# Voert code uit met een eigen seed en herstelt daarna de oorspronkelijke
# random-stream. Zo veranderen later toegevoegde variabelen niets aan de
# trekkingen van de variabelen die er al waren.
met_eigen_seed <- function(seed, expr) {
  oude_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit(assign(".Random.seed", oude_seed, envir = .GlobalEnv), add = TRUE)
  set.seed(seed)
  force(expr)
  invisible(NULL)
}


## 2. Achtergrondkenmerken ----------------------------------------------------

# Geslacht: 50,4% man / 48,6% vrouw / 0,9% anders (par. 3.1)
geslacht <- sample(
  c("man", "vrouw", "anders"),
  size = n, replace = TRUE, prob = c(0.504, 0.486, 0.010)
) |> factor(levels = c("man", "vrouw", "anders"))

# Leeftijd 16-35, exact het bereik en de verdeling uit het rapport (par. 3.1):
# 16-19 jaar: 20%, 20-24 jaar: 47%, 25-29 jaar: 23%, 30-35 jaar: 10%.
leeftijd_gewicht <- c(
  "16" = 5, "17" = 5, "18" = 5, "19" = 5,
  "20" = 9, "21" = 9, "22" = 9, "23" = 9, "24" = 9,
  "25" = 5, "26" = 5, "27" = 5, "28" = 5, "29" = 5,
  "30" = 2, "31" = 2, "32" = 2, "33" = 2, "34" = 2, "35" = 2
)
leeftijd <- sample(
  as.integer(names(leeftijd_gewicht)), size = n, replace = TRUE,
  prob = prop.table(leeftijd_gewicht)
)

# Opleidingsniveau: 2,5% laag / 28,7% midden / 68,8% hoog (par. 3.1)
# Let op: dit weerspiegelt de (hoogopgeleide) uitgaanderspopulatie, niet de
# algemene bevolking.
opleidingsniveau <- sample(
  c("laag", "midden", "hoog"),
  size = n, replace = TRUE, prob = c(0.025, 0.287, 0.688)
) |> factor(levels = c("laag", "midden", "hoog"))

man    <- as.numeric(geslacht == "man")
midden <- as.numeric(opleidingsniveau == "midden")
hoog   <- as.numeric(opleidingsniveau == "hoog")


## 3. Latente gebruiksgeneigdheid (voor de samenhang tussen middelen) --------
# Bifactor-structuur: een algemene "aanleg" voor middelengebruik, met daarop
# twee gecorreleerde clusters (alledaagse middelen vs. klassieke uitgaans-
# drugs), en per middel weer een eigen unieke component.

algemene_aanleg  <- rnorm(n)
cluster_legaal   <- 0.6 * algemene_aanleg + sqrt(1 - 0.6^2) * rnorm(n)
cluster_party    <- 0.6 * algemene_aanleg + sqrt(1 - 0.6^2) * rnorm(n)

maak_aanleg <- function(cluster, lading = 0.7) {
  lading * cluster + sqrt(1 - lading^2) * rnorm(n)
}

aanleg <- list(
  alcohol  = maak_aanleg(cluster_legaal),
  tabak    = maak_aanleg(cluster_legaal),
  vapen    = maak_aanleg(cluster_legaal),
  cannabis = maak_aanleg(cluster_legaal),
  xtc      = maak_aanleg(cluster_party),
  cocaine  = maak_aanleg(cluster_party),
  mmc      = maak_aanleg(cluster_party)
)


## 4. Parameters per middel, overgenomen uit het rapport ---------------------
# lft_ctrl / lft_pct: controlepunten voor de leeftijdsspline - de vier
# leeftijdscategorieen uit Tabel C.1 (16-19, 20-24, 25-29, 30-35 jaar),
# met als x-waarde het midden van elke categorie (17,5 / 22 / 27 / 32,5).
# freq: percentages in de volgorde van 'frequentie_labels' (Figuur 5.1).

frequentie_labels <- c(
  "een keer", "minder dan maandelijks", "eens per maand",
  "een paar keer per maand", "eens per week", "een paar keer per week",
  "(bijna) elke dag"
)

parameters <- list(
  alcohol = list(
    ooit = 99.4, jaar = 98.2, man = 98.3, vrouw = 98.2,
    opl = c(laag = 93.3, midden = 97.7, hoog = 98.7),
    lft_ctrl = c(17.5, 22, 27, 32.5),
    lft_pct  = c(97.6, 98.5, 98.6, 97.8),
    freq = c(0.2, 3.7, 3.5, 15.6, 25.3, 47.1, 4.7)
  ),
  tabak = list(
    ooit = 73.2, jaar = 58.9, man = 61.4, vrouw = 56.3,
    opl = c(laag = 78.6, midden = 67.3, hoog = 54.6),
    lft_ctrl = c(17.5, 22, 27, 32.5),
    lft_pct  = c(58.8, 60.5, 58.8, 51.9),
    freq = c(3.8, 19.2, 7.2, 10.1, 9.0, 13.3, 37.4)
  ),
  vapen = list(
    ooit = 59.9, jaar = 50.2, man = 47.9, vrouw = 52.5,
    opl = c(laag = 59.8, midden = 54.9, hoog = 47.8),
    lft_ctrl = c(17.5, 22, 27, 32.5),
    lft_pct  = c(61.6, 53.1, 43.3, 30.3),
    freq = c(10.5, 33.8, 11.5, 13.4, 8.3, 10.4, 12.0)
  ),
  cannabis = list(
    ooit = 76.4, jaar = 46.9, man = 54.2, vrouw = 39.5,
    opl = c(laag = 53.1, midden = 49.1, hoog = 45.7),
    lft_ctrl = c(17.5, 22, 27, 32.5),
    lft_pct  = c(49.2, 49.6, 43.6, 37.9),
    freq = c(12.0, 42.5, 10.7, 9.5, 6.5, 8.3, 10.5)
  ),
  xtc = list(
    ooit = 64.3, jaar = 53.8, man = 61.0, vrouw = 46.4,
    opl = c(laag = 53.2, midden = 48.6, hoog = 55.9),
    lft_ctrl = c(17.5, 22, 27, 32.5),
    lft_pct  = c(33.4, 55.7, 64.9, 59.9),
    freq = c(15.3, 73.3, 7.9, 3.1, 0.3, 0.1, 0.0)
  ),
  cocaine = list(
    ooit = 43.6, jaar = 33.5, man = 40.5, vrouw = 26.2,
    opl = c(laag = 42.7, midden = 33.6, hoog = 33.0),
    lft_ctrl = c(17.5, 22, 27, 32.5),
    lft_pct  = c(14.9, 32.0, 47.8, 44.2),
    freq = c(18.1, 54.6, 12.1, 11.3, 2.2, 1.3, 0.4)
  ),
  mmc = list(
    ooit = 41.2, jaar = 33.7, man = 39.6, vrouw = 27.5,
    opl = c(laag = 40.2, midden = 33.5, hoog = 33.5),
    lft_ctrl = c(17.5, 22, 27, 32.5),
    lft_pct  = c(22.3, 38.9, 35.5, 27.9),
    freq = c(21.4, 47.9, 13.3, 12.1, 3.5, 1.4, 0.2)
  )
)


## 5. Simulatie per middel -----------------------------------------------------

simuleer_middel <- function(p, aanleg_middel) {
  
  or_man    <- naar_logit(p$man) - naar_logit(p$vrouw)
  or_midden <- naar_logit(p$opl["midden"]) - naar_logit(p$opl["laag"])
  or_hoog   <- naar_logit(p$opl["hoog"])   - naar_logit(p$opl["laag"])
  
  lft_effect   <- maak_leeftijdseffect(leeftijd, p$lft_ctrl, p$lft_pct)
  lft_effect_c <- lft_effect - mean(lft_effect)   # centreren rond 0
  
  effecten <- or_man * man + or_midden * midden + or_hoog * hoog +
    lft_effect_c + 1.0 * aanleg_middel
  
  # --- ooit gebruikt --------------------------------------------------------
  b_ooit <- kalibreer_intercept(p$ooit, effecten)
  ooit   <- trek_binair(plogis(b_ooit + effecten))
  
  # --- laatste jaar gebruikt, gegeven ooit-gebruik --------------------------
  doel_conditioneel <- p$jaar / p$ooit * 100
  b_jaar <- kalibreer_intercept(doel_conditioneel, effecten[ooit == 1])
  laatste_jaar <- trek_binair(plogis(b_jaar + effecten), filter = ooit)
  
  # --- frequentie laatste jaar, gegeven laatste-jaar-gebruik ----------------
  frequentie <- rep(NA_character_, length(ooit)) |>
    factor(levels = frequentie_labels, ordered = TRUE)
  gebruikers <- which(laatste_jaar == 1)
  z <- aanleg_middel[gebruikers] + rnorm(length(gebruikers), sd = 0.5)
  frequentie[gebruikers] <- trek_frequentie(z, p$freq, frequentie_labels)
  
  data.frame(ooit = ooit, laatste_jaar = laatste_jaar, frequentie = frequentie)
}

# Trekt een antwoord op een stelling (5-punts eens/oneens-schaal + "weet niet").
# 'kans_weet_niet' en 'percentages' (5 stuks, exclusief weet-niet, hoeven niet
# op te tellen tot 100 - ze worden intern herschaald) komen uit het rapport.
# Wie geen "weet niet" antwoordt, krijgt een rangordegebaseerd antwoord op
# basis van z (zie trek_frequentie hierboven): hogere z = meer "mee eens".
stelling_labels <- c(
  "helemaal mee oneens", "mee oneens", "niet mee eens of oneens",
  "mee eens", "helemaal mee eens", "weet niet"
)

trek_stelling <- function(z, kans_weet_niet, percentages) {
  n_resp <- length(z)
  weet_niet <- rbinom(n_resp, 1, kans_weet_niet / 100) == 1
  uitkomst <- factor(rep(NA_character_, n_resp), levels = stelling_labels)
  uitkomst[weet_niet] <- "weet niet"
  
  overig <- which(!weet_niet)
  antwoord_overig <- trek_frequentie(
    z[overig], percentages, stelling_labels[1:5]
  )
  uitkomst[overig] <- as.character(antwoord_overig)
  uitkomst
}

# Trekt een aantal (sigaretten/glazen) als telvariabele met een lange
# rechterstaart (negatief-binomiaal), gegeven een gemiddelde 'mu' per
# respondent. 'dispersie' regelt hoe sterk de verdeling scheef is (kleiner
# getal = schever, met meer respondenten met een laag aantal en een kleine
# groep met een hoog aantal - typisch voor gebruikshoeveelheden).
trek_aantal <- function(mu, dispersie) {
  rnbinom(length(mu), mu = mu, size = dispersie) + 1  # +1: minimaal 1 op een dag dat men gebruikt
}

resultaten <- Map(simuleer_middel, parameters, aanleg)


## 6. Gebruikshoeveelheden op een uitgaansdag ---------------------------------
# Bron: Tabel 5.1 (gemiddelden per middel) en de tekst daaromheen (verschil
# man/vrouw voor alcohol). Omdat het rapport voor beide middelen een sterk
# rechtsscheve verdeling laat zien (gemiddelde >> modus), koppelen we het
# gemiddelde aantal aan de eigen gebruiksfrequentie: wie vaker gebruikt,
# gebruikt op een uitgaansdag doorgaans ook meer.

# --- Sigaretten op een uitgaansdag (alleen bij laatste-jaar-tabaksgebruik) --
# Gewogen over de gerealiseerde tabak-frequentieverdeling komt dit uit op een
# gemiddelde van ca. 10,1 sigaretten - vrijwel gelijk aan het rapportcijfer
# van 10,2 (Tabel 5.1, laatste-jaar-gebruikers op een uitgaansdag).
mu_sigaretten <- c(
  "een keer" = 2, "minder dan maandelijks" = 3, "eens per maand" = 4,
  "een paar keer per maand" = 5, "eens per week" = 7,
  "een paar keer per week" = 10, "(bijna) elke dag" = 18
)

sigaretten_uitgaansdag <- rep(NA_integer_, n)
rokers <- which(resultaten$tabak$laatste_jaar == 1)
mu_rokers <- mu_sigaretten[as.character(resultaten$tabak$frequentie[rokers])]
sigaretten_uitgaansdag[rokers] <- trek_aantal(mu_rokers, dispersie = 1.5)

# --- Glazen alcohol op een uitgaansdag (alleen bij laatste-jaar-alcoholgebruik) --
# Rapport: gemiddeld 5,1 glazen voor het uitgaan ("indrinken") + 6,1 glazen
# tijdens het uitgaan = ca. 11,2 glazen in totaal op een uitgaansdag, met
# mannen die meer drinken dan vrouwen (13,1 resp. 9,2 glazen, samengeteld).
mu_glazen_basis <- c(
  "een keer" = 5, "minder dan maandelijks" = 7, "eens per maand" = 8,
  "een paar keer per maand" = 9, "eens per week" = 10,
  "een paar keer per week" = 11, "(bijna) elke dag" = 13
)

drinkers <- which(resultaten$alcohol$laatste_jaar == 1)
mu_drinkers <- mu_glazen_basis[as.character(resultaten$alcohol$frequentie[drinkers])]
# mannen drinken op een uitgaansdag ca. 40% meer glazen dan vrouwen (rapport)
mu_drinkers <- mu_drinkers * ifelse(man[drinkers] == 1, 1.1, 0.78)

glazen_uitgaansdag <- rep(NA_integer_, n)
glazen_uitgaansdag[drinkers] <- trek_aantal(mu_drinkers, dispersie = 4)


## 7. Stellingen over acceptatie en verkrijgbaarheid --------------------------
# Bron: Figuur 8.2 (acceptatie onder vrienden) en Figuur 8.4 (verkrijgbaarheid).
# De antwoorden hangen samen met het eigen gebruik en met de onderliggende
# gebruiksgeneigdheid: wie zelf gebruikt (of in een gebruikerskring zit),
# vindt het middel logischerwijs vaker geaccepteerd en drugs makkelijker
# verkrijgbaar (vgl. sociale-normen-/normaliseringsliteratuur, bijv.
# Parker, Aldridge & Measham's normalisatiethese).

z_acceptatie_alcohol  <- aanleg$alcohol + 0.8 * resultaten$alcohol$laatste_jaar + rnorm(n, sd = 0.4)
z_acceptatie_xtc      <- aanleg$xtc     + 0.8 * resultaten$xtc$laatste_jaar     + rnorm(n, sd = 0.4)
z_acceptatie_cocaine  <- aanleg$cocaine + 0.8 * resultaten$cocaine$laatste_jaar + rnorm(n, sd = 0.4)
z_verkrijgbaarheid    <- algemene_aanleg + 0.6 * cluster_party + rnorm(n, sd = 0.4)

acceptatie_alcohol_vrienden <- trek_stelling(z_acceptatie_alcohol, kans_weet_niet = 0.3,
                                             percentages = c(1.9, 0.3, 0.5, 3.0, 94.1))
acceptatie_xtc_vrienden     <- trek_stelling(z_acceptatie_xtc, kans_weet_niet = 1.0,
                                             percentages = c(8.7, 6.4, 7.0, 27.5, 49.5))
acceptatie_cocaine_vrienden <- trek_stelling(z_acceptatie_cocaine, kans_weet_niet = 1.4,
                                             percentages = c(21.4, 18.3, 14.3, 24.5, 20.2))
makkelijk_aan_drugs_komen   <- trek_stelling(z_verkrijgbaarheid, kans_weet_niet = 5.8,
                                             percentages = c(3.0, 4.3, 5.2, 27.1, 54.5))


## 8. Algemene gezondheid -----------------------------------------------------
# Bron: rapporttekst "Algemene gezondheid" (par. 6.1, doorlopende tekst, geen
# apart tabel-/figuurnummer). Het rapport vraagt naar ervaren gezondheid op
# een 5-punts schaal "zeer slecht / slecht / niet goed·niet slecht / goed /
# zeer goed": zeer slecht 0,2% / slecht 4,1% / niet goed/niet slecht 20,8% /
# goed 58,9% / zeer goed 16,0%.
#
# Deze dataset gebruikt in plaats daarvan de standaard CBS/RIVM-schaal voor
# ervaren gezondheid: Uitstekend / Zeer goed / Goed / Matig / Slecht. Omdat
# het rapport GEEN percentages geeft op deze schaal, is de volgende
# (docenten-)omrekening gemaakt, die de totaalverhouding "goed of beter" vs.
# "matig/slecht" uit het rapport exact aanhoudt:
#   - Matig            = rapport "niet goed/niet slecht"        = 20,8%
#   - Slecht            = rapport "slecht" + "zeer slecht"        =  4,3%
#   - Goed              = rapport "goed" (1-op-1)                 = 58,9%
#   - Zeer goed + Uitstekend = rapport "zeer goed" (16,0%), opgesplitst
#     in een aanname-ratio van 65/35: Zeer goed = 10,4%, Uitstekend = 5,6%
#     (er is geen "Uitstekend"-categorie in het rapport om op te kalibreren;
#     de aanname is dat de ruimere top van de rapportschaal, "zeer goed",
#     zich op deze fijnere schaal verdeelt over de twee hoogste categorieen).
# Totaal: 4,3 + 20,8 + 58,9 + 10,4 + 5,6 = 100%. Het aandeel "goed of beter"
# (Goed+Zeer goed+Uitstekend = 74,9%) komt exact overeen met het rapport
# (goed 58,9% + zeer goed 16,0% = 74,9%).
#
# Ter info (niet gebruikt als kalibratiedoel, want andere populatie): in de
# algemene bevolking beoordeelt 87,7% (16-20 jr), 85,7% (20-30 jr) en 83,0%
# (30-40 jr) de eigen gezondheid als (zeer) goed (CBS, 2022) - uitgaanders
# scoren met 74,9% dus duidelijk lager dan leeftijdsgenoten in de algemene
# bevolking. Een mooi gespreksonderwerp voor de collegezaal: hoe kan een
# groep die er zelf tevreden uitziet toch systematisch lager scoren dan de
# algemene bevolking?
#
# Het rapport geeft GEEN uitsplitsing van ervaren gezondheid naar geslacht,
# leeftijd of middelengebruik. Om de variabele toch een realistische
# samenhang met de rest van de dataset te geven, is - als aanname van de
# docent, dus NIET uit het rapport - een negatief verband gelegd met de
# algemene gebruiksgeneigdheid en met zwaar (frequent) gebruik van tabak en
# cannabis, in lijn met de bredere gezondheidsliteratuur over de samenhang
# tussen middelengebruik en ervaren gezondheid. Dit is een aanname die
# expliciet te bespreken is met studenten: net als bij de leeftijdskeuze
# hierboven is transparantie over wat wel en niet rechtstreeks uit het
# rapport komt, essentieel bij het werken met een gesimuleerde dataset.

gezondheid_labels <- c("Slecht", "Matig", "Goed", "Zeer goed", "Uitstekend")
gezondheid_pct     <- c(4.3, 20.8, 58.9, 10.4, 5.6)

# "Zwaar" gebruik = minstens een paar keer per week (NA/geen gebruik telt als 0)
is_zwaar_gebruiker <- function(frequentie) {
  ifelse(!is.na(frequentie) & frequentie %in% c("een paar keer per week", "(bijna) elke dag"), 1, 0)
}
zwaar_tabak    <- is_zwaar_gebruiker(resultaten$tabak$frequentie)
zwaar_cannabis <- is_zwaar_gebruiker(resultaten$cannabis$frequentie)

# Hogere z = betere ervaren gezondheid
z_gezondheid <- -0.6 * algemene_aanleg - 0.4 * zwaar_tabak - 0.3 * zwaar_cannabis +
  rnorm(n, sd = 0.8)

ervaren_gezondheid <- trek_frequentie(z_gezondheid, gezondheid_pct, gezondheid_labels)


## 9. Wijze waarop drugs verkregen worden ------------------------------------
# Bron: Figuur 5.8 (par. 5.4, n = 4033 - laatste-jaar-gebruikers van drugs in
# het algemeen): koopt van een dealer 40,8% / koopt van vrienden of
# kennissen 27,2% / krijgt van vrienden of kennissen 25,6% / ontvangen via
# de post 1,5% / dropping 0% / anders 4,9%.
#
# Populatie: alleen laatste-jaar-gebruikers van minstens een van de vier
# "drugs" in deze dataset (cannabis, XTC, cocaine, 3-MMC) - net als in het
# rapport gaat het hier om een algemene vraag over drugs, niet per middel.
# Voor niet-gebruikers is deze variabele NA.
#
# Het rapport geeft geen uitsplitsing van deze wijze van verkrijgen naar
# geslacht, leeftijd, opleiding of gebruiksintensiteit. Als aanname van de
# docent (NIET uit het rapport, zie ook de kanttekeningen bij leeftijd en
# ervaren gezondheid hierboven) is de keuze tussen dealer en vrienden
# gekoppeld aan de gebruiksintensiteit over de vier drugs samen: frequentere/
# zwaardere gebruikers hebben vaker een vaste dealer, incidentele gebruikers
# krijgen of kopen vaker via vrienden (vgl. routine-activity- en
# marktbetrokkenheidstheorie uit de criminologie). De kleine restcategorieen
# (post, dropping, anders) zijn - bij gebrek aan een theoretische link -
# onafhankelijk van de gebruiksintensiteit getrokken.

verkrijgen_labels <- c(
  "koopt van een dealer", "koopt van vrienden/kennissen",
  "krijgt van vrienden/kennissen", "ontvangen via de post",
  "dropping", "anders"
)

# Gebruikt minstens een van de vier drugs in het laatste jaar
drug_gebruiker <- pmax(
  resultaten$cannabis$laatste_jaar, resultaten$xtc$laatste_jaar,
  resultaten$cocaine$laatste_jaar, resultaten$mmc$laatste_jaar
)

# Combinatiescore van gebruiksintensiteit over de vier drugs (0 voor
# niet-gebruikers van dat middel, hoger voor frequenter/meervoudig gebruik)
intensiteit_drugs <- rowSums(sapply(
  list(resultaten$cannabis$frequentie, resultaten$xtc$frequentie,
       resultaten$cocaine$frequentie, resultaten$mmc$frequentie),
  function(f) ifelse(is.na(f), 0, as.numeric(f))
))

manier_verkrijgen_drugs <- factor(rep(NA_character_, n), levels = verkrijgen_labels)
gebruikers_drugs <- which(drug_gebruiker == 1)

# Stap 1: kleine restcategorie, los van gebruiksintensiteit (1,5+0+4,9=6,4%)
is_restcategorie <- rbinom(length(gebruikers_drugs), 1, 0.064) == 1
rest_gebruikers  <- gebruikers_drugs[is_restcategorie]
manier_verkrijgen_drugs[rest_gebruikers] <- sample(
  c("ontvangen via de post", "dropping", "anders"),
  size = length(rest_gebruikers), replace = TRUE,
  prob = c(1.5, 0, 4.9)
)

# Stap 2: overigen verdelen over dealer/vrienden, gekoppeld aan intensiteit.
# De drie percentages (25,6 / 27,2 / 40,8) worden herschaald zodat ze precies
# optellen tot 100% binnen deze subgroep (93,6% van alle drugsgebruikers).
hoofd_gebruikers  <- gebruikers_drugs[!is_restcategorie]
hoofd_percentages <- c(25.6, 27.2, 40.8)
hoofd_percentages <- hoofd_percentages / sum(hoofd_percentages) * 100

z_verkrijgen <- 0.7 * scale(intensiteit_drugs[hoofd_gebruikers])[, 1] +
  0.5 * cluster_party[hoofd_gebruikers] + rnorm(length(hoofd_gebruikers), sd = 0.6)

manier_verkrijgen_drugs[hoofd_gebruikers] <- as.character(trek_frequentie(
  z_verkrijgen, hoofd_percentages,
  c("krijgt van vrienden/kennissen", "koopt van vrienden/kennissen", "koopt van een dealer")
))


## 10. Gemoedstoestand op dinsdag na XTC-gebruik in het weekend -------------
# LET OP: dit is een volledig FICTIEVE variabele, NIET afkomstig uit het
# rapport. Ze is toegevoegd op uitdrukkelijk verzoek van de docent, als
# oefenmateriaal voor bijvoorbeeld correlatie- of regressie-opdrachten met
# een continue uitkomstmaat. Score van 0 (negatief) tot 100 (positief).
#
# Populatie: alleen laatste-jaar-XTC-gebruikers (resultaten$xtc$laatste_jaar
# == 1) - voor de rest van de steekproef is de variabele NA.
#
# Opgegeven specificatie:
#   - gemiddelde ca. 60, standaardafwijking ca. 15
#   - matig NEGATIEVE samenhang met de gebruiksfrequentie van XTC - conform de
#     literatuur over de "midweek dip"/serotoninedepletie na MDMA-gebruik:
#     frequentere gebruikers ervaren doorgaans een sterkere stemmingsdaling
#     enkele dagen na gebruik (vgl. Parrott, 2001; Curran & Travill, 1997).
#   - hogere leeftijd samenhangend met een relatief betere gemoedstoestand
#   - ongeveer 40% van de respondenten rondt het antwoord af op een vijftal
#     (0, 5, 10, ..., 100), de rest geeft een "los" getal.
# De leeftijdssamenhang blijft een aanname van de docent (net als bij de
# eerdere fictieve/deels-fictieve variabelen in dit script), niet uit het
# rapport afgeleid; de richting van de samenhang met gebruiksfrequentie is nu
# wel in lijn met de MDMA-literatuur.

xtc_gebruikers <- which(resultaten$xtc$laatste_jaar == 1)
freq_xtc_num   <- as.numeric(resultaten$xtc$frequentie[xtc_gebruikers])  # 1 = "een keer" ... 7 = "(bijna) elke dag"

# Gestandaardiseerde voorspellers binnen de groep XTC-gebruikers
freq_z     <- scale(freq_xtc_num)[, 1]
leeftijd_z <- scale(leeftijd[xtc_gebruikers])[, 1]

# Gewichten zo gekozen dat de samenhang met frequentie "matig negatief" is
# (r ~ -0,3) en met leeftijd kleiner-positief ("relatief beter", r ~ 0,15);
# de rest is ruis, zodanig geschaald dat de totale z-score ongeveer sd = 1
# heeft.
gewicht_freq     <- -0.30
gewicht_leeftijd <- 0.15
gewicht_ruis     <- sqrt(max(0, 1 - gewicht_freq^2 - gewicht_leeftijd^2))

z_gemoed <- gewicht_freq * freq_z + gewicht_leeftijd * leeftijd_z +
  gewicht_ruis * rnorm(length(xtc_gebruikers))

# Terugschalen naar gemiddelde 60, sd 15, en begrenzen tot [0, 100]
ruwe_score <- 60 + 15 * z_gemoed
ruwe_score <- pmin(pmax(ruwe_score, 0), 100)

# Afrondgedrag: ca. 40% rondt af op een vijftal, de rest geeft een willekeurig
# geheel getal (zoals bij een 0-100-schaal in een vragenlijst vaak gebeurt).
rondt_op_vijftal <- rbinom(length(xtc_gebruikers), 1, 0.40) == 1
score_afgerond <- ifelse(rondt_op_vijftal,
                         round(ruwe_score / 5) * 5,
                         round(ruwe_score))

gemoed_dinsdag_na_xtc <- rep(NA_integer_, n)
gemoed_dinsdag_na_xtc[xtc_gebruikers] <- as.integer(score_afgerond)


## 11. Aanvullende variabelen (eigen random-stream) ---------------------------
# Deze sectie voegt toe: amfetamine, stedelijkheid, de waardering van het
# uitgaansleven, de gemoedstoestand na 3-MMC en amfetamine, en per middel een
# 'gevoelstemperatuur'.
#
# BELANGRIJK: alle trekkingen hieronder gebeuren in een EIGEN random-stream
# (eigen seed, zie 'met_eigen_seed' in sectie 1). Daardoor blijft de
# hoofd-random-stream exact gelijk aan die van de eerdere versie van dit
# script, en veranderen de individuele scores op ALLE eerder bestaande
# variabelen (en het husselen/de missings verderop) niet.

met_eigen_seed(2027, {
  
  ## 11.1 Amfetamine (ooit / laatste jaar / frequentie) ------------------------
  # Bron: Tabel 4.1, Tabel C.1 en Figuur 5.1 van het rapport. Behoort tot het
  # cluster van klassieke uitgaansdrugs (net als XTC, cocaine en 3-MMC).
  parameters$amfetamine <- list(
    ooit = 33.0, jaar = 20.5, man = 25.1, vrouw = 15.8,
    opl = c(laag = 29.5, midden = 19.9, hoog = 20.4),
    lft_ctrl = c(17.5, 22, 27, 32.5),
    lft_pct  = c(7.9, 17.9, 31.7, 31.4),
    freq = c(26.9, 55.0, 9.3, 5.3, 1.8, 0.8, 0.9)
  )
  aanleg$amfetamine     <- maak_aanleg(cluster_party)
  resultaten$amfetamine <- simuleer_middel(parameters$amfetamine, aanleg$amfetamine)
  
  ## 11.2 Stedelijkheid ---------------------------------------------------------
  # CBS-indeling naar omgevingsadressendichtheid. De CBS-klassen zijn zo
  # gekozen dat ze in de Nederlandse bevolking ongeveer even groot zijn
  # (grofweg 20% per klasse). Uitgaanders wonen vaker stedelijk (in het rapport
  # hangt een grotere stedelijkheid samen met meer gebruik van o.a. XTC,
  # cannabis, 3-MMC, cocaine en amfetamine; par. 'Stedelijkheid'), dus de
  # verdeling is verschoven naar de sterk stedelijke klassen.
  # DOCENTENAANNAME (niet uit rapport): 28 / 26 / 19 / 15 / 12 procent.
  stedelijkheid_labels <- c("zeer sterk stedelijk", "sterk stedelijk",
                            "matig stedelijk", "weinig stedelijk", "niet stedelijk")
  stedelijkheid_pct    <- c(28, 26, 19, 15, 12)
  
  # Zwakke samenhang met de aanleg voor uitgaansdrugs (richting conform rapport)
  z_stedelijk <- 0.30 * cluster_party + rnorm(n)
  stedelijkheid <- trek_frequentie(z_stedelijk, rev(stedelijkheid_pct), rev(stedelijkheid_labels))
  stedelijkheid <- factor(as.character(stedelijkheid), levels = stedelijkheid_labels, ordered = TRUE)
  stedelijkheid_num <- 6 - as.integer(stedelijkheid)   # 5 = zeer sterk ... 1 = niet stedelijk
  
  ## 11.3 Waardering uitgaansleven in de woonplaats (1-10) ----------------------
  # FICTIEF (niet uit rapport). Gemiddelde ca. 7,3, sd ca. 1,3, redelijk sterk
  # positief verband (r ca. 0,5) met stedelijkheid: stedelijke uitgaanders zijn
  # tevredener over het aanbod. Afgerond op gehele cijfers tussen 1 en 10.
  z_waardering <- 0.55 * scale(stedelijkheid_num)[, 1] + sqrt(1 - 0.55^2) * rnorm(n)
  waardering_uitgaansleven <- as.integer(pmin(pmax(round(7.3 + 1.3 * z_waardering), 1), 10))
  
  ## 11.4 Gemoedstoestand dinsdag na 3-MMC en na amfetamine --------------------
  # FICTIEF (niet uit rapport), zelfde opzet als 'gemoed_dinsdag_na_xtc' in
  # sectie 10 (0-100, sd ca. 15, matig negatief verband met gebruiksfrequentie,
  # klein positief verband met leeftijd, ca. 40% afronding op vijftallen).
  # Alleen het gemiddelde verschilt: 3-MMC iets lager dan XTC (ca. 55),
  # amfetamine iets hoger (ca. 65). Populatie: laatste-jaar-gebruikers.
  simuleer_gemoed <- function(resultaat, gemiddelde, sd_score = 15) {
    gebruikers <- which(resultaat$laatste_jaar == 1)
    freq_z     <- scale(as.numeric(resultaat$frequentie[gebruikers]))[, 1]
    leeftijd_z <- scale(leeftijd[gebruikers])[, 1]
    w_freq <- -0.30; w_lft <- 0.15
    w_ruis <- sqrt(max(0, 1 - w_freq^2 - w_lft^2))
    z <- w_freq * freq_z + w_lft * leeftijd_z + w_ruis * rnorm(length(gebruikers))
    ruw <- pmin(pmax(gemiddelde + sd_score * z, 0), 100)
    op_vijftal <- rbinom(length(gebruikers), 1, 0.40) == 1
    afgerond <- ifelse(op_vijftal, round(ruw / 5) * 5, round(ruw))
    uitkomst <- rep(NA_integer_, n)
    uitkomst[gebruikers] <- as.integer(afgerond)
    uitkomst
  }
  gemoed_dinsdag_na_mmc        <- simuleer_gemoed(resultaten$mmc, gemiddelde = 55)
  gemoed_dinsdag_na_amfetamine <- simuleer_gemoed(resultaten$amfetamine, gemiddelde = 65)
  
  ## 11.5 Gevoelstemperatuur per middel (0-100) --------------------------------
  # FICTIEF (niet uit rapport): hoe men zich in het algemeen tegenover het
  # middel voelt (0 = heel negatief/koud, 100 = heel positief/warm), zoals een
  # 'feeling thermometer' in attitudeonderzoek. Alle respondenten kunnen
  # scoren, ook niet-gebruikers.
  #   - Het gemiddelde per middel is een volledig verzonnen docentenaanname.
  #     Alleen de onderlinge rangorde is losjes geinspireerd op de ervaren
  #     schadelijkheid in het rapport (par. 6.2: regelmatig gebruik nogal/erg
  #     schadelijk: cocaine 93,6%, 3-MMC 81,5%, XTC 67,6%); de temperaturen
  #     zelf staan NIET in het rapport.
  #   - Meer gebruik = hogere temperatuur (r ca. 0,5 met een gebruiksniveau
  #     van 0 = nooit, 1 = ooit, 2 = laatste jaar, + frequentie 1-7).
  #   - Ca. 3% willekeurige missende waarden per variabele.
  temperatuur_param <- list(     # c(gemiddelde, sd)
    alcohol = c(70, 18), tabak = c(35, 20), vapen = c(40, 20),
    cannabis = c(55, 22), xtc = c(50, 22), cocaine = c(30, 22),
    mmc = c(35, 22), amfetamine = c(35, 22)
  )
  gevoelstemperatuur <- list()
  for (middel in names(temperatuur_param)) {
    r <- resultaten[[middel]]
    niveau <- r$ooit + r$laatste_jaar + ifelse(is.na(r$frequentie), 0, as.numeric(r$frequentie))
    if (middel == "tabak") {
      # Voor tabak hangt de temperatuur ook redelijk sterk samen (r ca. 0,5-0,6)
      # met het aantal sigaretten op een uitgaansdag (bij rokers). Alleen deze
      # temperatuur wordt hierdoor anders; sigaretten_uitgaansdag zelf blijft
      # ongewijzigd. Niet-rokers (NA op sigaretten) krijgen alleen het
      # gebruiksniveau als voorspeller. Het aantal trekkingen blijft gelijk,
      # dus de temperaturen van de andere middelen veranderen niet.
      z_niveau <- scale(niveau)[, 1]
      z_sig    <- rep(0, n)
      rokers_t <- which(!is.na(sigaretten_uitgaansdag))
      z_sig[rokers_t] <- scale(sigaretten_uitgaansdag[rokers_t])[, 1]
      voorspeller <- scale(0.35 * z_niveau + 0.65 * z_sig)[, 1]
      z_temp <- 0.55 * voorspeller + sqrt(1 - 0.55^2) * rnorm(n)
    } else {
      z_temp <- 0.50 * scale(niveau)[, 1] + sqrt(1 - 0.50^2) * rnorm(n)
    }
    score  <- round(pmin(pmax(temperatuur_param[[middel]][1] + temperatuur_param[[middel]][2] * z_temp, 0), 100))
    score[rbinom(n, 1, 0.03) == 1] <- NA
    gevoelstemperatuur[[middel]] <- as.integer(score)
  }
})


## 11b. Werk, uitgaansgedrag en bezoek aan uitgaansgelegenheden -----------------
# LET OP: alle variabelen in deze sectie zijn FICTIEF (niet uit het rapport),
# toegevoegd op verzoek van de docent als oefenmateriaal. Verdelingen en
# samenhangen zijn docentenaannames. Ook hier geldt: de trekkingen gebeuren
# in een EIGEN random-stream, zodat alle eerdere scores gelijk blijven.
#
# Volgorde van afleiding:
#   1. voornaamste_bezigheid, betaalde_baan en baan_aantal_uren (werk)
#   2. bezoek aan bar/huisfeest/concert/club/dance in de afgelopen 4 weken
#      (hangen mede af van gebruik, gezondheid, stedelijkheid, waardering van
#      het uitgaansleven en het aantal werkuren)
#   3. aant_dagen_uitgaan_4wk (hangt samen met de bezoekvariabelen)

met_eigen_seed(2029, {
  
  z_std <- function(x) scale(x)[, 1]
  lft_z <- z_std(leeftijd)
  opl_z <- z_std(as.numeric(opleidingsniveau))
  
  ## 11b.1 Voornaamste bezigheid ----------------------------------------------
  # Student ca. 40% / werkende ca. 55% / niet-werkzaam ca. 5%. Oudere
  # respondenten zijn vaker werkende dan student.
  voornaamste_bezigheid <- rep(NA_character_, n)
  niet_werkzaam <- sample(n, round(0.05 * n))
  voornaamste_bezigheid[niet_werkzaam] <- "niet-werkzaam"
  overig <- setdiff(seq_len(n), niet_werkzaam)
  z_werk <- 0.8 * lft_z[overig] + rnorm(length(overig))
  voornaamste_bezigheid[overig] <- as.character(
    trek_frequentie(z_werk, c(40, 55) / 95 * 100, c("student", "werkende"))
  )
  voornaamste_bezigheid <- factor(voornaamste_bezigheid,
                                  levels = c("student", "werkende", "niet-werkzaam"))
  
  ## 11b.2 Betaalde baan (omvang) -----------------------------------------------
  # Totaal: geen ca. 12% / minder dan 12 uur ca. 13% / 12-35 uur ca. 30% /
  # minimaal 36 uur ca. 45%. De verdeling is consistent met de bezigheid:
  # niet-werkzamen hebben geen baan, werkenden werken minstens 12 uur,
  # studenten hebben meestal geen of een kleine baan. Binnen elke groep hebben
  # hoger opgeleiden en oudere respondenten vaker een grotere baan (lichte
  # positieve samenhang).
  baan_labels <- c("geen", "minder dan 12 uur p.w.", "12-35 uur p.w.", "minimaal 36 uur p.w.")
  baan_pct <- list(                          # in % van de totale steekproef
    "student"       = c(7, 13, 18, 2),
    "werkende"      = c(0, 0, 12, 43),
    "niet-werkzaam" = c(5, 0, 0, 0)
  )
  z_baan <- 0.5 * lft_z + 0.3 * opl_z + rnorm(n)
  betaalde_baan <- rep(NA_character_, n)
  for (groep in names(baan_pct)) {
    idx <- which(voornaamste_bezigheid == groep)
    pct <- baan_pct[[groep]] / sum(baan_pct[[groep]]) * 100
    betaalde_baan[idx] <- as.character(trek_frequentie(z_baan[idx], pct, baan_labels))
  }
  betaalde_baan <- factor(betaalde_baan, levels = baan_labels, ordered = TRUE)
  
  ## 11b.3 Aantal uren betaald werk per week ------------------------------------
  # Alleen voor wie een betaalde baan heeft (anders NA); de waarden liggen
  # binnen de categorie van betaalde_baan. Licht positieve samenhang met de
  # waardering van het uitgaansleven (binnen elke categorie).
  trek_uren <- list(
    "minder dan 12 uur p.w." = function(k) pmin(pmax(round(rnorm(k, 8, 2.5)), 2), 11),
    "12-35 uur p.w."         = function(k) pmin(pmax(round(rnorm(k, 24, 6)), 12), 35),
    "minimaal 36 uur p.w."   = function(k) sample(36:48, k, replace = TRUE,
      prob = c(0.26, 0.05, 0.05, 0.05, 0.37, 0.04, 0.03, 0.02, 0.03, 0.03, 0.03, 0.02, 0.02))
  )
  waard_z <- z_std(waardering_uitgaansleven)
  baan_aantal_uren <- rep(NA_integer_, n)
  for (categorie in names(trek_uren)) {
    idx <- which(betaalde_baan == categorie)
    if (length(idx) == 0) next
    waarden <- sort(trek_uren[[categorie]](length(idx)))
    z_uren  <- 0.3 * waard_z[idx] + rnorm(length(idx))
    baan_aantal_uren[idx[order(z_uren)]] <- as.integer(waarden)
  }
  
  ## 11b.4 Bezoek aan uitgaansgelegenheden in de afgelopen 4 weken (ja/nee) ------
  # Logistisch model per gelegenheid; het intercept wordt gekalibreerd op het
  # gewenste percentage 'ja'. De effecten zijn log-odds per standaarddeviatie:
  # ca. 0,2-0,3 = licht, 0,5 = redelijk, 0,8-0,9 = sterk.
  gebruiksniveau <- function(r) r$laatste_jaar + ifelse(is.na(r$frequentie), 0, as.numeric(r$frequentie))
  
  alcohol_z <- z_std(z_std(gebruiksniveau(resultaten$alcohol)) +
                       z_std(ifelse(is.na(glazen_uitgaansdag), 0, glazen_uitgaansdag)))
  sigaret_z <- z_std(ifelse(is.na(sigaretten_uitgaansdag), 0, sigaretten_uitgaansdag))
  andere_z  <- z_std(gebruiksniveau(resultaten$cannabis) + gebruiksniveau(resultaten$xtc) +
                       gebruiksniveau(resultaten$cocaine) + gebruiksniveau(resultaten$mmc) +
                       gebruiksniveau(resultaten$amfetamine))
  xtc_z     <- z_std(gebruiksniveau(resultaten$xtc))
  cocaine_z <- z_std(gebruiksniveau(resultaten$cocaine))
  amfet_z   <- z_std(gebruiksniveau(resultaten$amfetamine))
  gezond_z  <- z_std(as.integer(ervaren_gezondheid))     # hoger = gezonder
  steden_z  <- z_std(stedelijkheid_num)                  # hoger = stedelijker
  uren_z    <- z_std(ifelse(is.na(baan_aantal_uren), 0, baan_aantal_uren))
  
  # Algemene uitgaansneiging: gedeelde latente factor (zorgt dat bezoeken aan
  # verschillende gelegenheden onderling samenhangen) + licht negatieve
  # samenhang met gezondheid en werkuren, licht positieve samenhang met
  # stedelijkheid en waardering van het uitgaansleven.
  uitgaan_latent <- rnorm(n)
  algemeen <- 0.6 * uitgaan_latent - 0.25 * gezond_z + 0.20 * steden_z +
    0.20 * waard_z - 0.60 * uren_z
  
  trek_bezoek <- function(specifiek, doel_pct) {
    effecten <- specifiek + algemeen
    b <- kalibreer_intercept(doel_pct, effecten)
    rbinom(n, 1, plogis(b + effecten))
  }
  
  bezoek_bar_4wk      <- trek_bezoek(0.80 * alcohol_z + 0.50 * sigaret_z + 0.25 * andere_z, 80)
  bezoek_huisfeest_4wk <- trek_bezoek(0.70 * alcohol_z + 0.50 * sigaret_z + 0.30 * andere_z, 50)
  bezoek_concert_4wk  <- trek_bezoek(0.30 * alcohol_z + 0.20 * sigaret_z, 40)
  bezoek_club_4wk     <- trek_bezoek(0.90 * xtc_z + 0.70 * cocaine_z + 0.35 * amfet_z, 35)
  bezoek_dance_4wk    <- trek_bezoek(0.90 * xtc_z + 0.70 * cocaine_z + 0.35 * amfet_z, 30)
  
  ## 11b.5 Aantal dagen uitgegaan in de afgelopen 4 weken ----------------------
  # Gemiddelde ca. 6,5 dagen, sd ca. 4 (negatief-binomiaal, max. 28 dagen).
  # De waarden worden gekoppeld aan de bezoekvariabelen via hun rang, zodat de
  # verdeling exact klopt en de samenhang positief is. Wie een gelegenheid
  # heeft bezocht is minstens 1 dag uitgegaan.
  bezoeken_som <- bezoek_bar_4wk + bezoek_huisfeest_4wk + bezoek_concert_4wk +
    bezoek_club_4wk + bezoek_dance_4wk
  z_dagen <- 0.6 * z_std(bezoeken_som) + 0.2 * uitgaan_latent + 0.7 * rnorm(n)
  dagen_waarden <- sort(pmin(rnbinom(n, mu = 6.5, size = 4.45), 28))
  aant_dagen_uitgaan_4wk <- integer(n)
  aant_dagen_uitgaan_4wk[order(z_dagen)] <- as.integer(dagen_waarden)
  aant_dagen_uitgaan_4wk <- ifelse(bezoeken_som >= 1, pmax(aant_dagen_uitgaan_4wk, 1L), aant_dagen_uitgaan_4wk)
})


## 11c. Bruto maandinkomen (eigen random-stream) -----------------------------
# LET OP: FICTIEF (niet uit het rapport; het rapport bevat geen inkomens). Een
# redelijk realistisch bruto maandinkomen UIT BETAALD WERK (in euro's), op
# basis van het demografische profiel. Opzet: inkomen = werkuren per maand x
# bruto uurloon. De volgende samenhangen volgen daaruit:
#   - werk: wie meer uren werkt verdient meer (uren per week x 4,33 weken);
#     wie geen betaalde baan heeft, heeft geen inkomen uit werk (NA).
#   - opleiding: het basisuurloon is hoger bij een hoger opleidingsniveau
#     (docentenaanname: laag 13 / midden 15,50 / hoog 19 euro bruto per uur
#     voor 22-jarigen).
#   - leeftijd: tot 22 jaar loopt het uurloon op richting het basisniveau
#     (jeugdlonen en bijbaantjes: ca. 45% op 16 jaar, ca. 80% op 20 jaar),
#     daarna groeit het met ca. 3% per jaar ervaring.
#   - geslacht: vrouwen verdienen gemiddeld 5% minder per uur (gender pay gap,
#     docentenaanname); 'anders' is als referentie behandeld (geen verschil).
#   - lognormale ruis (sd ca. 0,2) voor onverklaarde verschillen.
#   - zelfrapportage: ca. 60% geeft een bedrag afgerond op 50 euro, de rest
#     op 10 euro; ca. 5% van de werkenden vult het inkomen niet in (NA).

met_eigen_seed(2031, {
  basis_uurloon <- c(laag = 13, midden = 15.5, hoog = 19)[as.character(opleidingsniveau)]
  
  leeftijdsfactor <- pmin(1, 0.45 + 0.09 * (leeftijd - 16)) * (1 + 0.03 * pmax(leeftijd - 22, 0))
  geslachtsfactor <- ifelse(geslacht == "vrouw", 0.95, 1)
  
  uurloon <- basis_uurloon * leeftijdsfactor * geslachtsfactor * exp(rnorm(n, 0, 0.2))
  inkomen_ruw <- baan_aantal_uren * 4.33 * uurloon        # NA zonder betaalde baan
  
  rond_op_vijftig <- rbinom(n, 1, 0.60) == 1
  bruto_maandinkomen <- as.integer(ifelse(rond_op_vijftig,
                                          round(inkomen_ruw / 50) * 50,
                                          round(inkomen_ruw / 10) * 10))
  bruto_maandinkomen[rbinom(n, 1, 0.05) == 1] <- NA      # wil/kan niet invullen
})


## 12. Dataset samenstellen ---------------------------------------------------

drugs <- data.frame(
  respondentnr     = 1:n,
  geslacht         = geslacht,
  leeftijd         = leeftijd,
  opleidingsniveau = opleidingsniveau,
  stedelijkheid    = stedelijkheid
)

for (middel in names(resultaten)) {
  drugs[[paste0(middel, "_ooit")]]          <- resultaten[[middel]]$ooit
  drugs[[paste0(middel, "_laatste_jaar")]]  <- resultaten[[middel]]$laatste_jaar
  drugs[[paste0(middel, "_frequentie")]]    <- resultaten[[middel]]$frequentie
  drugs[[paste0("gevoelstemperatuur_", middel)]] <- gevoelstemperatuur[[middel]]
}

drugs$sigaretten_uitgaansdag       <- sigaretten_uitgaansdag
drugs$glazen_alcohol_uitgaansdag   <- glazen_uitgaansdag
drugs$acceptatie_alcohol_vrienden  <- acceptatie_alcohol_vrienden
drugs$acceptatie_xtc_vrienden      <- acceptatie_xtc_vrienden
drugs$acceptatie_cocaine_vrienden  <- acceptatie_cocaine_vrienden
drugs$makkelijk_aan_drugs_komen    <- makkelijk_aan_drugs_komen
drugs$ervaren_gezondheid           <- ervaren_gezondheid
drugs$manier_verkrijgen_drugs      <- manier_verkrijgen_drugs
drugs$gemoed_dinsdag_na_xtc        <- gemoed_dinsdag_na_xtc
drugs$gemoed_dinsdag_na_mmc        <- gemoed_dinsdag_na_mmc
drugs$gemoed_dinsdag_na_amfetamine <- gemoed_dinsdag_na_amfetamine
drugs$waardering_uitgaansleven     <- waardering_uitgaansleven
drugs$voornaamste_bezigheid        <- voornaamste_bezigheid
drugs$betaalde_baan                <- betaalde_baan
drugs$baan_aantal_uren                  <- baan_aantal_uren
drugs$bruto_maandinkomen           <- bruto_maandinkomen
drugs$bezoek_bar_4wk               <- bezoek_bar_4wk
drugs$bezoek_huisfeest_4wk         <- bezoek_huisfeest_4wk
drugs$bezoek_concert_4wk           <- bezoek_concert_4wk
drugs$bezoek_club_4wk              <- bezoek_club_4wk
drugs$bezoek_dance_4wk             <- bezoek_dance_4wk
drugs$aant_dagen_uitgaan_4wk       <- aant_dagen_uitgaan_4wk

# Kolomvolgorde in drie groepen:
#   A. demografische variabelen (incl. werk)
#   B. per middel alle variabelen bij elkaar (gebruik, hoeveelheden,
#      acceptatie, gemoed na gebruik, gevoelstemperatuur)
#   C. uitgaansgedrag, attitudes en overige variabelen
extra_per_middel <- list(
  alcohol    = c("glazen_alcohol_uitgaansdag", "acceptatie_alcohol_vrienden"),
  tabak      = "sigaretten_uitgaansdag",
  xtc        = c("acceptatie_xtc_vrienden", "gemoed_dinsdag_na_xtc"),
  cocaine    = "acceptatie_cocaine_vrienden",
  mmc        = "gemoed_dinsdag_na_mmc",
  amfetamine = "gemoed_dinsdag_na_amfetamine"
)
middelen_volgorde <- c("alcohol", "tabak", "vapen", "cannabis",
                       "xtc", "cocaine", "mmc", "amfetamine")

kolomvolgorde <- c(
  "respondentnr", "geslacht", "leeftijd", "opleidingsniveau", "stedelijkheid",
  "voornaamste_bezigheid", "betaalde_baan", "baan_aantal_uren", "bruto_maandinkomen",
  unlist(lapply(middelen_volgorde, function(m) c(
    paste0(m, c("_ooit", "_laatste_jaar", "_frequentie")),
    extra_per_middel[[m]],
    paste0("gevoelstemperatuur_", m)
  ))),
  "bezoek_bar_4wk", "bezoek_huisfeest_4wk", "bezoek_concert_4wk",
  "bezoek_club_4wk", "bezoek_dance_4wk", "aant_dagen_uitgaan_4wk",
  "makkelijk_aan_drugs_komen", "waardering_uitgaansleven",
  "ervaren_gezondheid", "manier_verkrijgen_drugs"
)
stopifnot(setequal(kolomvolgorde, names(drugs)), !anyDuplicated(kolomvolgorde))
drugs <- drugs[, kolomvolgorde]

# Optioneel: een beetje item-nonrespons, zodat studenten met NA's leren omgaan.
voeg_missings_toe <- TRUE
if (voeg_missings_toe) {
  drugs$opleidingsniveau[sample(n, 6)] <- NA
  drugs$xtc_ooit[sample(n, 4)]         <- NA
  drugs$cocaine_ooit[sample(n, 4)]     <- NA
}


## 13. Controle: kloppen de cijfers met het rapport? -------------------------

cat("\n--- Gerealiseerde vs. gerapporteerde prevalenties (laatste jaar, %) ---\n")
for (middel in names(parameters)) {
  gerealiseerd <- mean(drugs[[paste0(middel, "_laatste_jaar")]], na.rm = TRUE) * 100
  cat(sprintf("%-10s gerealiseerd: %5.1f  |  rapport: %5.1f\n",
              middel, gerealiseerd, parameters[[middel]]$jaar))
}

cat("\n--- Controle trechterlogica (moet overal 0 zijn) ---\n")
for (middel in names(parameters)) {
  fout <- sum(drugs[[paste0(middel, "_laatste_jaar")]] > drugs[[paste0(middel, "_ooit")]], na.rm = TRUE)
  cat(sprintf("%-10s fouten: %d\n", middel, fout))
}

cat("\n--- Cannabis laatste jaar naar geslacht (%) (rapport: man 54,2 / vrouw 39,5) ---\n")
print(round(prop.table(table(drugs$geslacht, drugs$cannabis_laatste_jaar), 1) * 100, 1))

cat("\n--- Samenhang tussen middelen (laatste jaar, phi-coefficient) ---\n")
laatste_jaar_vars <- drugs[, grep("_laatste_jaar$", names(drugs))]
print(round(cor(laatste_jaar_vars, use = "pairwise.complete.obs"), 2))

cat("\n--- Sigaretten op een uitgaansdag: gerealiseerd gemiddelde ---\n")
cat(sprintf("gemiddelde: %.1f  |  rapport: 10,2\n", mean(drugs$sigaretten_uitgaansdag, na.rm = TRUE)))

cat("\n--- Glazen alcohol op een uitgaansdag: gerealiseerd gemiddelde naar geslacht ---\n")
print(round(tapply(drugs$glazen_alcohol_uitgaansdag, drugs$geslacht, mean, na.rm = TRUE), 1))
cat("(rapport, indrinken + uitgaan samen: man ca. 13,1 / vrouw ca. 9,2)\n")

cat("\n--- Acceptatie alcohol/XTC/cocaine onder vrienden (%) ---\n")
print(round(prop.table(table(drugs$acceptatie_alcohol_vrienden)) * 100, 1))
print(round(prop.table(table(drugs$acceptatie_xtc_vrienden)) * 100, 1))
print(round(prop.table(table(drugs$acceptatie_cocaine_vrienden)) * 100, 1))

cat("\n--- Samenhang: eigen cocainegebruik en acceptatie cocaine onder vrienden ---\n")
print(round(prop.table(table(drugs$cocaine_laatste_jaar, drugs$acceptatie_cocaine_vrienden), 1) * 100, 1))

cat("\n--- Ervaren gezondheid (%) (doel, omgerekend uit rapport: Slecht 4,3 / Matig 20,8 / Goed 58,9 / Zeer goed 10,4 / Uitstekend 5,6) ---\n")
print(round(prop.table(table(drugs$ervaren_gezondheid)) * 100, 1))
cat(sprintf("Aandeel 'Goed of beter' gerealiseerd: %.1f%%  |  rapport (goed+zeer goed): 74,9%%\n",
            mean(drugs$ervaren_gezondheid %in% c("Goed", "Zeer goed", "Uitstekend")) * 100))

cat("\n--- Ervaren gezondheid naar zware tabak/cannabisgebruikers (docentenaanname, niet uit rapport) ---\n")
print(round(prop.table(table(zwaar_tabak, drugs$ervaren_gezondheid), 1) * 100, 1))

cat("\n--- Manier waarop drugs verkregen worden (%) (rapport: dealer 40,8 / koopt vrienden 27,2 / krijgt vrienden 25,6 / post 1,5 / dropping 0 / anders 4,9) ---\n")
print(round(prop.table(table(drugs$manier_verkrijgen_drugs)) * 100, 1))

cat("\n--- Samenhang: gebruiksintensiteit (0 = geen van de vier drugs) en manier van verkrijgen (docentenaanname) ---\n")
print(round(tapply(intensiteit_drugs, drugs$manier_verkrijgen_drugs, mean), 1))

cat("\n--- Gemoedstoestand dinsdag na XTC-gebruik (FICTIEF, niet uit rapport) ---\n")
cat(sprintf("gemiddelde: %.1f (doel ca. 60)  |  sd: %.1f (doel ca. 15)\n",
            mean(drugs$gemoed_dinsdag_na_xtc, na.rm = TRUE),
            sd(drugs$gemoed_dinsdag_na_xtc, na.rm = TRUE)))
cat(sprintf("correlatie met XTC-gebruiksfrequentie: %.2f (doel: matig negatief, ca. -0,3 - conform de literatuur)\n",
            cor(as.numeric(drugs$xtc_frequentie), drugs$gemoed_dinsdag_na_xtc, use = "pairwise.complete.obs")))
cat(sprintf("correlatie met leeftijd: %.2f (doel: klein-matig positief, ca. 0,15)\n",
            cor(drugs$leeftijd, drugs$gemoed_dinsdag_na_xtc, use = "pairwise.complete.obs")))
cat(sprintf("aandeel score deelbaar door 5: %.1f%% (doel ca. 40%% + toevalstreffers vanuit de rest)\n",
            mean(drugs$gemoed_dinsdag_na_xtc[!is.na(drugs$gemoed_dinsdag_na_xtc)] %% 5 == 0) * 100))


cat("\n--- NIEUW: amfetamine (rapport laatste jaar: 20,5%; ooit 33,0%) ---\n")
print(round(prop.table(table(drugs$amfetamine_frequentie)) * 100, 1))

cat("\n--- NIEUW: stedelijkheid (%) (docentenaanname: 28 / 26 / 19 / 15 / 12) ---\n")
print(round(prop.table(table(drugs$stedelijkheid)) * 100, 1))

cat("\n--- NIEUW: waardering uitgaansleven (FICTIEF, 1-10) ---\n")
cat(sprintf("gemiddelde: %.1f (doel ca. 7,3)  |  sd: %.1f (doel ca. 1,3)  |  r met stedelijkheid: %.2f (doel ca. 0,5)\n",
            mean(drugs$waardering_uitgaansleven), sd(drugs$waardering_uitgaansleven),
            cor(drugs$waardering_uitgaansleven, 6 - as.integer(drugs$stedelijkheid))))

cat("\n--- NIEUW: gemoed dinsdag na 3-MMC en amfetamine (FICTIEF) ---\n")
for (v in c("gemoed_dinsdag_na_xtc", "gemoed_dinsdag_na_mmc", "gemoed_dinsdag_na_amfetamine")) {
  m <- sub("gemoed_dinsdag_na_", "", v)
  cat(sprintf("%-30s gem: %.1f  sd: %.1f  r met frequentie: %.2f  r met leeftijd: %.2f\n", v,
              mean(drugs[[v]], na.rm = TRUE), sd(drugs[[v]], na.rm = TRUE),
              cor(as.numeric(drugs[[paste0(m, "_frequentie")]]), drugs[[v]], use = "pairwise.complete.obs"),
              cor(drugs$leeftijd, drugs[[v]], use = "pairwise.complete.obs")))
}

cat("\n--- NIEUW: gevoelstemperatuur per middel (FICTIEF): gemiddelde, aantal NA, r met gebruiksniveau ---\n")
for (m in middelen_volgorde) {
  v <- drugs[[paste0("gevoelstemperatuur_", m)]]
  niveau <- resultaten[[m]]$ooit + resultaten[[m]]$laatste_jaar +
    ifelse(is.na(resultaten[[m]]$frequentie), 0, as.numeric(resultaten[[m]]$frequentie))
  # let op: rijen zijn nog niet gehusseld op dit punt, dus de volgorde klopt
  cat(sprintf("%-11s gem: %5.1f  NA: %2d  r: %.2f\n", m, mean(v, na.rm = TRUE), sum(is.na(v)),
              cor(niveau, v, use = "pairwise.complete.obs")))
}


cat("\n--- NIEUW: werk (FICTIEF) ---\n")
print(round(prop.table(table(drugs$voornaamste_bezigheid)) * 100, 1))
print(round(prop.table(table(drugs$betaalde_baan)) * 100, 1))
print(table(drugs$voornaamste_bezigheid, drugs$betaalde_baan))
cat(sprintf("r(betaalde_baan, leeftijd) = %.2f | r(betaalde_baan, opleiding) = %.2f\n",
            cor(as.numeric(drugs$betaalde_baan), drugs$leeftijd),
            cor(as.numeric(drugs$betaalde_baan), as.numeric(drugs$opleidingsniveau), use = "complete.obs")))
print(tapply(drugs$baan_aantal_uren, drugs$betaalde_baan, function(x) if (all(is.na(x))) c(n = 0) else c(n = sum(!is.na(x)), min = min(x, na.rm = TRUE), gem = round(mean(x, na.rm = TRUE), 1), max = max(x, na.rm = TRUE))))

cat("\n--- NIEUW: bezoek aan uitgaansgelegenheden, afgelopen 4 weken (% ja; doel: bar 80 / huisfeest 50 / concert 40 / club 35 / dance 30) ---\n")
bezoek_vars <- c("bezoek_bar_4wk", "bezoek_huisfeest_4wk", "bezoek_concert_4wk", "bezoek_club_4wk", "bezoek_dance_4wk")
print(round(colMeans(drugs[, bezoek_vars]) * 100, 1))

cat("\n--- NIEUW: samenhang (Pearson r) tussen bezoekvariabelen en gebruik/overig ---\n")
gebruiksniveau_ctrl <- function(m) resultaten[[m]]$laatste_jaar +
  ifelse(is.na(resultaten[[m]]$frequentie), 0, as.numeric(resultaten[[m]]$frequentie))
ctrl_data <- cbind(
  drugs[, c(bezoek_vars, "aant_dagen_uitgaan_4wk")],
  alcohol_gebruik = gebruiksniveau_ctrl("alcohol"),
  glazen          = ifelse(is.na(drugs$glazen_alcohol_uitgaansdag), 0, drugs$glazen_alcohol_uitgaansdag),
  sigaretten      = ifelse(is.na(drugs$sigaretten_uitgaansdag), 0, drugs$sigaretten_uitgaansdag),
  xtc_gebruik     = gebruiksniveau_ctrl("xtc"),
  cocaine_gebruik = gebruiksniveau_ctrl("cocaine"),
  amfetamine_gebruik = gebruiksniveau_ctrl("amfetamine"),
  cannabis_gebruik   = gebruiksniveau_ctrl("cannabis"),
  gezondheid      = as.integer(drugs$ervaren_gezondheid),
  stedelijkheid   = 6 - as.integer(drugs$stedelijkheid),
  waardering      = drugs$waardering_uitgaansleven,
  baan_aantal_uren     = drugs$baan_aantal_uren
)
print(round(cor(ctrl_data, use = "pairwise.complete.obs")[
  c(bezoek_vars, "aant_dagen_uitgaan_4wk"),
  c("alcohol_gebruik", "glazen", "sigaretten", "cannabis_gebruik", "xtc_gebruik", "cocaine_gebruik",
    "amfetamine_gebruik", "gezondheid", "stedelijkheid", "waardering", "baan_aantal_uren")], 2))

cat("\n--- NIEUW: aantal dagen uitgegaan, afgelopen 4 weken (doel: gem. 6,5, sd 4) ---\n")
cat(sprintf("gemiddelde: %.1f | sd: %.1f | min: %d | max: %d\n",
            mean(drugs$aant_dagen_uitgaan_4wk), sd(drugs$aant_dagen_uitgaan_4wk),
            min(drugs$aant_dagen_uitgaan_4wk), max(drugs$aant_dagen_uitgaan_4wk)))
print(round(cor(drugs[, c(bezoek_vars, "aant_dagen_uitgaan_4wk")])["aant_dagen_uitgaan_4wk", bezoek_vars], 2))


cat("\n--- NIEUW: bruto maandinkomen uit werk (FICTIEF, euro) ---\n")
print(summary(drugs$bruto_maandinkomen))
cat("Aantal NA:", sum(is.na(drugs$bruto_maandinkomen)), "| waarvan zonder baan:", sum(drugs$betaalde_baan == "geen"), "\n")
cat("\nGemiddeld inkomen naar betaalde baan:\n")
print(round(tapply(drugs$bruto_maandinkomen, drugs$betaalde_baan, mean, na.rm = TRUE)))
cat("\nGemiddeld inkomen naar opleidingsniveau (alleen minstens 36 uur p.w.):\n")
print(round(tapply(drugs$bruto_maandinkomen[drugs$betaalde_baan == "minimaal 36 uur p.w."],
                   drugs$opleidingsniveau[drugs$betaalde_baan == "minimaal 36 uur p.w."], mean, na.rm = TRUE)))
cat("\nGemiddeld inkomen naar geslacht (alleen minstens 36 uur p.w.):\n")
print(round(tapply(drugs$bruto_maandinkomen[drugs$betaalde_baan == "minimaal 36 uur p.w."],
                   drugs$geslacht[drugs$betaalde_baan == "minimaal 36 uur p.w."], mean, na.rm = TRUE)))
cat(sprintf("\nr(inkomen, leeftijd) = %.2f | r(inkomen, opleiding) = %.2f | r(inkomen, werkuren) = %.2f\n",
            cor(drugs$bruto_maandinkomen, drugs$leeftijd, use = "complete.obs"),
            cor(drugs$bruto_maandinkomen, as.numeric(drugs$opleidingsniveau), use = "complete.obs"),
            cor(drugs$bruto_maandinkomen, drugs$baan_aantal_uren, use = "complete.obs")))


## 13b. "Weet niet" bij de frequentievariabelen ------------------------------
# Bij elke _frequentie-variabele geven enkele laatste-jaar-gebruikers (per
# variabele willekeurig 8 tot 12 respondenten) als antwoord "weet niet". Dit is
# een docentenaanname (het rapport geeft hier geen aantallen voor), bedoeld
# als oefening in het omgaan met 'weet niet'-antwoorden.
# De trekking gebeurt in een EIGEN random-stream (zie 'met_eigen_seed'), zodat
# alle andere scores in de dataset gelijk blijven aan de vorige versie.
# De variabelen worden hiermee een gewone (niet-geordende) factor, omdat
# "weet niet" geen plek heeft in de volgorde van de frequentiecategorieen;
# studenten kunnen "weet niet" zelf naar NA hercoderen.
# Let op: 'makkelijk_aan_drugs_komen' en de acceptatievariabelen hebben al
# "weet niet"-antwoorden (percentages uit het rapport, sectie 7).

met_eigen_seed(2028, {
  for (frequentie_var in grep("_frequentie$", names(drugs), value = TRUE)) {
    gebruikers_met_antwoord <- which(!is.na(drugs[[frequentie_var]]))
    aantal_weet_niet <- min(sample(8:12, 1), length(gebruikers_met_antwoord))
    gekozen <- sample(gebruikers_met_antwoord, aantal_weet_niet)
    antwoorden <- as.character(drugs[[frequentie_var]])
    antwoorden[gekozen] <- "weet niet"
    drugs[[frequentie_var]] <- factor(antwoorden, levels = c(frequentie_labels, "weet niet"))
  }
})


## 13c. Missende waarden bij de uitgaansvariabelen ---------------------------
# Willekeurige item-nonrespons (docentenaanname): ca. 3% missend per
# bezoekvariabele (10 respondenten) en ca. 4,5% bij aant_dagen_uitgaan_4wk
# (16 respondenten). Eigen random-stream, zodat alle andere scores gelijk
# blijven. Dit gebeurt na de controles hierboven, zodat die op de volledige
# data rekenen.

met_eigen_seed(2030, {
  for (v in c("bezoek_bar_4wk", "bezoek_huisfeest_4wk", "bezoek_concert_4wk",
              "bezoek_club_4wk", "bezoek_dance_4wk")) {
    drugs[[v]][sample(n, 10)] <- NA
  }
  drugs$aant_dagen_uitgaan_4wk[sample(n, 16)] <- NA
})


## 14. Rijen husselen, met een niet-drinker in de eerste vijf rijen ----------
# Puur voor onderwijsdoeleinden: bij 98% laatste-jaar-alcoholgebruik bestaat
# anders een reele kans dat de eerste rijen (head(drugs)) allemaal precies
# hetzelfde alcohol_laatste_jaar-patroon laten zien, wat bij het inspecteren
# van de dataset in college een vertekend beeld geeft. respondentnr blijft
# het oorspronkelijke, unieke ID - alleen de rijvolgorde verandert.

niet_drinkers <- which(drugs$alcohol_laatste_jaar == 0)
if (length(niet_drinkers) == 0) {
  warning("Geen enkele respondent met alcohol_laatste_jaar == 0 - herschikking overgeslagen.")
} else {
  gekozen_niet_drinker <- sample(niet_drinkers, 1)
  overige_rijen        <- sample(setdiff(seq_len(nrow(drugs)), gekozen_niet_drinker))
  positie               <- sample(1:5, 1)  # willekeurige plek tussen rij 1 en 5
  nieuwe_volgorde <- append(overige_rijen, gekozen_niet_drinker, after = positie - 1)
  
  drugs <- drugs[nieuwe_volgorde, ]
  rownames(drugs) <- NULL
}

## 15. Ja/nee-variabelen omzetten naar nominale factoren --------------------
# Alle 0/1-gebruiksvariabelen (ooit en laatste jaar, voor alle zeven middelen)
# worden omgezet naar een nominale factor met de categorieen "nee" en "ja".
# Dit gebeurt bewust pas helemaal aan het eind, zodat alle berekeningen en
# controles hierboven op de numerieke 0/1-codering kunnen rekenen. Ontbrekende
# waarden (NA) blijven NA. De volgorde van de levels is nee, ja (dus nee =
# referentiecategorie in bijvoorbeeld een logistische regressie).

ja_nee_variabelen <- grep("_(ooit|laatste_jaar)$", names(drugs), value = TRUE)

for (variabele in ja_nee_variabelen) {
  drugs[[variabele]] <- factor(drugs[[variabele]], levels = c(0, 1), labels = c("nee", "ja"))
}

# Ook de bezoekvariabelen (bar, huisfeest, concert, club, dance) zijn ja/nee
for (variabele in grep("^bezoek_.*_4wk$", names(drugs), value = TRUE)) {
  drugs[[variabele]] <- factor(drugs[[variabele]], levels = c(0, 1), labels = c("nee", "ja"))
}

head(drugs[, c("respondentnr", "geslacht", "leeftijd", "alcohol_laatste_jaar")])


## 16. Hercodeer variabelen voor practica ------------------------

library(dplyr)

# hercoderen van cannabis_frequentie
drugs$cannabis_frequentie_her2 <- 
  recode_values(drugs$cannabis_frequentie,
                "een keer"                ~ "maandelijks of minder",
                "minder dan maandelijks"  ~ "maandelijks of minder",
                "eens per maand"          ~ "maandelijks of minder",
                "een paar keer per maand" ~ "maandelijks of minder",
                "eens per week"           ~ "wekelijks",
                "een paar keer per week"  ~ "wekelijks",
                "(bijna) elke dag"        ~ "wekelijks",
                "weet niet"               ~  NA)

# hercoderen van baan_aantal_uren
drugs$baan_aantal_uren_cat2 <- recode_values(drugs$baan_aantal_uren,
                                                   0:12  ~ "0-12 uur",
                                                   13:35 ~ "13-35 uur",
                                                   36:48 ~ "36-48 uur",
                                                   NA    ~ NA)
# hercoderen van stedelijkheid
drugs$stedelijkheid_2cat2 <- 
  recode_values(drugs$stedelijkheid,
                "zeer sterk stedelijk" ~ "(zeer) sterk stedelijk",
                "sterk stedelijk"      ~ "(zeer) sterk stedelijk",
                "matig stedelijk"      ~ "niet-matig stedelijk",
                "weinig stedelijk"     ~ "niet-matig stedelijk",
                "niet stedelijk"       ~ "niet-matig stedelijk",
                NA                     ~  NA)

# hercoderen van makkelijk_aan_drugs_komen
drugs$makkelijk_aan_drugs_komen_her2 <- 
  recode_values(drugs$makkelijk_aan_drugs_komen,
                "helemaal mee oneens"     ~ "niet-redelijk mee eens",
                "mee oneens"              ~ "niet-redelijk mee eens",
                "niet mee eens of oneens" ~ "niet-redelijk mee eens",
                "mee eens"                ~ "niet-redelijk mee eens",
                "helemaal mee eens"       ~ "sterk mee eens",
                "weet niet"               ~  NA,
                NA                        ~  NA)

## 17. Opslaan ----------------------------------------------------------------
# Wordt weggeschreven naar een 'data/' submap van de werkmap; deze wordt
# aangemaakt als hij nog niet bestaat.

dir.create("data", showWarnings = FALSE)
write.csv2(drugs, "data/data_uitgaan.csv", row.names = FALSE)
saveRDS(drugs, "data/data_uitgaan.rds")