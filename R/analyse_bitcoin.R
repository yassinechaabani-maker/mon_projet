# ============================================================
# PROJET : Analyse exploratoire et volatilite du Bitcoin
# Source unique des donnees : API publique Binance Spot
# Periode : du 24/11/2021 au dernier jour complet disponible
# Niveau : 1ere annee Ingenieurs en Statistique
#
# EXECUTION :
# 1) Ouvrir le projet dans RStudio.
# 2) Definir le dossier du projet comme repertoire de travail.
# 3) Executer ce script entierement.
#
# Le script telecharge les donnees, les nettoie, calcule les
# indicateurs, produit les graphiques et genere les macros
# statistiques utilisees par le poster LaTeX.
# ============================================================

# ---------------------------
# 0. Packages necessaires
# ---------------------------
packages <- c(
  "httr", "jsonlite", "tidyverse", "lubridate",
  "slider", "scales", "broom"
)

a_installer <- packages[
  !packages %in% rownames(installed.packages())
]

if (length(a_installer) > 0) {
  install.packages(a_installer, repos = "https://cloud.r-project.org")
}

invisible(lapply(packages, library, character.only = TRUE))

# ---------------------------
# 1. Parametres du projet
# ---------------------------
SYMBOL <- "BTCUSDT"
INTERVAL <- "1d"
DATE_DEBUT <- as.Date("2021-11-24")

# On s'arrete a la veille : la bougie du jour courant
# n'est pas encore complete.
DATE_FIN <- Sys.Date() - 1

BASE_URL <- "https://data-api.binance.vision/api/v3/klines"

dir.create("data", showWarnings = FALSE, recursive = TRUE)
dir.create("figures", showWarnings = FALSE, recursive = TRUE)
dir.create("poster", showWarnings = FALSE, recursive = TRUE)

cat("\n============================================\n")
cat("PROJET BITCOIN - EXTRACTION ET ANALYSE\n")
cat("Periode :", as.character(DATE_DEBUT), "au",
    as.character(DATE_FIN), "\n")
cat("Paire :", SYMBOL, "| Frequence :", INTERVAL, "\n")
cat("============================================\n\n")

# ---------------------------
# 2. Fonction de conversion date -> millisecondes Unix
# ---------------------------
date_vers_ms <- function(date) {
  as.numeric(as.POSIXct(date, tz = "UTC")) * 1000
}

# Binance accepte au maximum 1000 bougies par requete.
# La fonction avance d'un jour apres la derniere bougie recue.
telecharger_klines <- function(date_debut, date_fin) {

  debut_ms <- date_vers_ms(date_debut)
  # Borne de fin inclusive : derniere milliseconde du jour DATE_FIN
  fin_ms <- date_vers_ms(date_fin + 1) - 1

  curseur <- debut_ms
  liste_pages <- list()
  numero_page <- 1

  repeat {
    cat("Telechargement du lot", numero_page, "...\n")

    reponse <- httr::GET(
      url = BASE_URL,
      query = list(
        symbol = SYMBOL,
        interval = INTERVAL,
        startTime = format(curseur, scientific = FALSE),
        endTime = format(fin_ms, scientific = FALSE),
        limit = 1000
      ),
      httr::timeout(30)
    )

    httr::stop_for_status(reponse)

    contenu <- httr::content(
      reponse,
      as = "text",
      encoding = "UTF-8"
    )

    page <- jsonlite::fromJSON(
      contenu,
      simplifyVector = FALSE
    )

    if (length(page) == 0) {
      break
    }

    page_table <- purrr::map_dfr(page, function(ligne) {
      tibble::tibble(
        open_time = as.numeric(ligne[[1]]),
        Open = as.numeric(ligne[[2]]),
        High = as.numeric(ligne[[3]]),
        Low = as.numeric(ligne[[4]]),
        Close = as.numeric(ligne[[5]]),
        Volume_BTC = as.numeric(ligne[[6]]),
        close_time = as.numeric(ligne[[7]]),
        Volume_USDT = as.numeric(ligne[[8]]),
        nombre_transactions = as.numeric(ligne[[9]])
      )
    })

    liste_pages[[length(liste_pages) + 1]] <- page_table

    derniere_date_ms <- max(page_table$open_time, na.rm = TRUE)
    nouveau_curseur <- derniere_date_ms + 86400000

    if (nrow(page_table) < 1000 || nouveau_curseur > fin_ms) {
      break
    }

    # Protection contre une boucle infinie
    if (nouveau_curseur <= curseur) {
      stop("Le curseur de pagination n'avance plus.")
    }

    curseur <- nouveau_curseur
    numero_page <- numero_page + 1
    Sys.sleep(0.2)
  }

  if (length(liste_pages) == 0) {
    stop("Aucune donnee recue. Verifier la connexion et le symbole BTCUSDT.")
  }

  dplyr::bind_rows(liste_pages) |>
    dplyr::distinct(open_time, .keep_all = TRUE) |>
    dplyr::arrange(open_time)
}

# ---------------------------
# 3. Extraction depuis l'API Binance
# ---------------------------
brut <- telecharger_klines(DATE_DEBUT, DATE_FIN)

# Conversion du temps d'ouverture en date UTC
bitcoin <- brut |>
  mutate(
    Date = as.Date(
      as.POSIXct(open_time / 1000,
                 origin = "1970-01-01",
                 tz = "UTC")
    )
  ) |>
  filter(Date >= DATE_DEBUT, Date <= DATE_FIN) |>
  arrange(Date)

# ---------------------------
# 4. Controle et nettoyage
# ---------------------------
cat("\n--- CONTROLE DE QUALITE ---\n")
cat("Lignes avant nettoyage :", nrow(bitcoin), "\n")
cat("Dates dupliquees :", sum(duplicated(bitcoin$Date)), "\n")
cat("Valeurs manquantes :", sum(is.na(bitcoin)), "\n")

# Les valeurs manquantes sur les variables essentielles sont retirees.
# On ne supprime pas automatiquement les rendements extremes :
# ils peuvent correspondre a de vrais mouvements du marche.
bitcoin <- bitcoin |>
  distinct(Date, .keep_all = TRUE) |>
  filter(
    !is.na(Date),
    !is.na(Open), !is.na(High), !is.na(Low),
    !is.na(Close), !is.na(Volume_BTC),
    Open > 0, High > 0, Low > 0, Close > 0,
    Volume_BTC >= 0,
    High >= Low,
    High >= pmax(Open, Close),
    Low <= pmin(Open, Close)
  ) |>
  arrange(Date)

if (nrow(bitcoin) < 100) {
  stop("Trop peu d'observations apres nettoyage : verifier les donnees.")
}

# ---------------------------
# 5. Creation des variables statistiques
# ---------------------------
bitcoin <- bitcoin |>
  mutate(
    # Rendement simple en pourcentage
    rendement_simple = 100 * (Close / lag(Close) - 1),

    # Rendement logarithmique en pourcentage
    rendement_log = 100 * log(Close / lag(Close)),

    # Amplitude intrajournaliere relative en pourcentage
    amplitude_journaliere = 100 * (High - Low) / Open,

    Annee = lubridate::year(Date),

    # Logarithme du volume en USDT (utile pour le nuage de points)
    log_volume = log1p(Volume_USDT)
  )

# Volatilite glissante sur 30 jours :
# ecart-type des rendements logarithmiques sur les 30 observations
# precedentes, annualise par sqrt(365), puis exprime en pourcentage.
bitcoin <- bitcoin |>
  mutate(
    volatilite_30j = slider::slide_dbl(
      rendement_log,
      ~ sd(.x, na.rm = TRUE) * sqrt(365),
      .before = 29,
      .complete = TRUE
    ) * 100
  )

# ---------------------------
# 6. Export du jeu de donnees nettoye
# ---------------------------
readr::write_csv(bitcoin, "data/bitcoin_5ans.csv")
cat("\nFichier cree : data/bitcoin_5ans.csv\n")

# ---------------------------
# 7. Statistiques descriptives
# ---------------------------
rendements <- bitcoin$rendement_log
rendements_valides <- rendements[is.finite(rendements)]

statistiques <- tibble(
  Indicateur = c(
    "Nombre d'observations",
    "Prix de cloture moyen (USDT)",
    "Prix de cloture median (USDT)",
    "Prix minimum (USDT)",
    "Prix maximum (USDT)",
    "Rendement logarithmique moyen (%)",
    "Mediane des rendements log (%)",
    "Ecart-type des rendements log (%)",
    "Premier quartile des rendements log (%)",
    "Troisieme quartile des rendements log (%)",
    "Volatilite annualisee globale (%)"
  ),
  Valeur = c(
    nrow(bitcoin),
    mean(bitcoin$Close, na.rm = TRUE),
    median(bitcoin$Close, na.rm = TRUE),
    min(bitcoin$Close, na.rm = TRUE),
    max(bitcoin$Close, na.rm = TRUE),
    mean(rendements_valides),
    median(rendements_valides),
    sd(rendements_valides),
    quantile(rendements_valides, 0.25),
    quantile(rendements_valides, 0.75),
    sd(rendements_valides) * sqrt(365)
  )
)

print(statistiques, n = Inf)
readr::write_csv(statistiques, "data/statistiques_descriptives.csv")

# Resume annuel : dispersion des rendements par annee
resume_annuel <- bitcoin |>
  group_by(Annee) |>
  summarise(
    nombre_jours = sum(!is.na(rendement_log)),
    rendement_moyen = mean(rendement_log, na.rm = TRUE),
    volatilite_journaliere = sd(rendement_log, na.rm = TRUE),
    volatilite_annualisee = volatilite_journaliere * sqrt(365),
    volume_moyen_BTC = mean(Volume_BTC, na.rm = TRUE),
    .groups = "drop"
  )

readr::write_csv(resume_annuel, "data/resume_annuel.csv")
print(resume_annuel)

# ---------------------------
# 8. Analyse statistique simple : volume et amplitude des rendements
# ---------------------------
donnees_modele <- bitcoin |>
  filter(
    is.finite(log_volume),
    is.finite(rendement_log)
  ) |>
  mutate(abs_rendement = abs(rendement_log))

modele <- lm(abs_rendement ~ log_volume, data = donnees_modele)
resume_modele <- broom::tidy(modele)
resume_modele_global <- broom::glance(modele)

cat("\n--- REGRESSION LINEAIRE SIMPLE ---\n")
print(summary(modele))
cat("\nAttention : une association statistique ne prouve pas une causalite.\n")

readr::write_csv(resume_modele, "data/resultats_regression.csv")

# ---------------------------
# 9. Graphiques ggplot2
# ---------------------------
theme_projet <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11, color = "grey35"),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# Figure 1 : evolution du prix de cloture
p_prix <- ggplot(bitcoin, aes(Date, Close)) +
  geom_line(color = "#1769AA", linewidth = 0.55) +
  scale_y_continuous(labels = scales::label_dollar(prefix = "$")) +
  labs(
    title = "Evolution du prix du Bitcoin",
    subtitle = "Prix de cloture journalier BTC/USDT",
    x = "Date", y = "Prix de cloture (USDT)"
  ) +
  theme_projet

ggsave("figures/prix_bitcoin.png", p_prix,
       width = 11, height = 5.5, dpi = 300)

# Figure 2 : distribution des rendements logarithmiques
p_rendements <- ggplot(
  bitcoin |> filter(is.finite(rendement_log)),
  aes(rendement_log)
) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 60, fill = "#4C9F70", color = "white"
  ) +
  geom_density(color = "#173F5F", linewidth = 0.9) +
  labs(
    title = "Distribution des rendements journaliers",
    subtitle = "Rendements logarithmiques en pourcentage",
    x = "Rendement logarithmique (%)", y = "Densite"
  ) +
  theme_projet

ggsave("figures/rendements_bitcoin.png", p_rendements,
       width = 8, height = 5.5, dpi = 300)

# Figure 3 : volatilite glissante annualisee sur 30 jours
p_volatilite <- ggplot(
  bitcoin |> filter(is.finite(volatilite_30j)),
  aes(Date, volatilite_30j)
) +
  geom_line(color = "#D1495B", linewidth = 0.55) +
  labs(
    title = "Volatilite glissante du Bitcoin",
    subtitle = "Ecart-type des rendements sur 30 jours, annualise",
    x = "Date", y = "Volatilite annualisee (%)"
  ) +
  theme_projet

ggsave("figures/volatilite_bitcoin.png", p_volatilite,
       width = 11, height = 5.5, dpi = 300)

# Figure 4 : relation entre volume et valeur absolue du rendement
p_volume <- ggplot(
  donnees_modele,
  aes(log_volume, abs_rendement)
) +
  geom_point(alpha = 0.22, color = "#52796F") +
  geom_smooth(method = "lm", se = TRUE, color = "#D1495B") +
  labs(
    title = "Volume et amplitude des rendements",
    subtitle = "Nuage de points et tendance lineaire",
    x = "log(1 + volume quotidien en USDT)",
    y = "|Rendement logarithmique| (%)"
  ) +
  theme_projet

ggsave("figures/volume_volatilite.png", p_volume,
       width = 8, height = 5.5, dpi = 300)

# Figure 5 : boxplots annuels des rendements
p_boxplot <- ggplot(
  bitcoin |> filter(is.finite(rendement_log)),
  aes(factor(Annee), rendement_log)
) +
  geom_boxplot(fill = "#F4A261", alpha = 0.8, outlier.alpha = 0.25) +
  labs(
    title = "Dispersion annuelle des rendements",
    x = "Annee", y = "Rendement logarithmique (%)"
  ) +
  theme_projet

ggsave("figures/boxplot_annuel.png", p_boxplot,
       width = 8, height = 5.5, dpi = 300)

# ---------------------------
# 10. Indicateurs destines au poster LaTeX
# ---------------------------
fmt <- function(x, digits = 2) {
  format(round(as.numeric(x), digits),
         nsmall = digits, decimal.mark = "{,}",
         big.mark = " ", scientific = FALSE, trim = TRUE)
}

periode_txt <- paste(
  format(min(bitcoin$Date), "%d/%m/%Y"),
  "au",
  format(max(bitcoin$Date), "%d/%m/%Y")
)

vol_globale <- sd(rendements_valides) * sqrt(365) * 100
prix_debut <- bitcoin$Close[which.min(bitcoin$Date)]
prix_fin <- bitcoin$Close[which.max(bitcoin$Date)]
variation_totale <- 100 * (prix_fin / prix_debut - 1)
r2 <- resume_modele_global$r.squared

# LaTeX utilise des accolades pour les commandes.
# Les macros sont generees pour que le poster affiche les resultats du run.
lignes_latex <- c(
  paste0("\\newcommand{\\PeriodeEtude}{", periode_txt, "}"),
  paste0("\\newcommand{\\NombreObservations}{", nrow(bitcoin), "}"),
  paste0("\\newcommand{\\PrixInitial}{", fmt(prix_debut), "}"),
  paste0("\\newcommand{\\PrixFinal}{", fmt(prix_fin), "}"),
  paste0("\\newcommand{\\VariationTotale}{", fmt(variation_totale), "}"),
  paste0("\\newcommand{\\VolatiliteGlobale}{", fmt(vol_globale), "}"),
  paste0("\\newcommand{\\RendementMoyen}{", fmt(mean(rendements_valides)), "}"),
  paste0("\\newcommand{\\EcartTypeRendement}{", fmt(sd(rendements_valides)), "}"),
  paste0("\\newcommand{\\MedianeRendement}{", fmt(median(rendements_valides)), "}"),
  paste0("\\newcommand{\\Q1Rendement}{", fmt(quantile(rendements_valides, 0.25)), "}"),
  paste0("\\newcommand{\\Q3Rendement}{", fmt(quantile(rendements_valides, 0.75)), "}"),
  paste0("\\newcommand{\\RCarre}{", fmt(r2, 3), "}")
)

writeLines(
  lignes_latex,
  "poster/resultats_poster.tex",
  useBytes = TRUE
)

# ---------------------------
# 11. Messages finaux et controles
# ---------------------------
cat("\n============================================\n")
cat("ANALYSE TERMINEE\n")
cat("Observations :", nrow(bitcoin), "\n")
cat("Periode reelle :", periode_txt, "\n")
cat("Prix initial :", round(prix_debut, 2), "USDT\n")
cat("Prix final :", round(prix_fin, 2), "USDT\n")
cat("Variation totale :", round(variation_totale, 2), "%\n")
cat("Volatilite annualisee globale :", round(vol_globale, 2), "%\n")
cat("R2 regression :", round(r2, 3), "\n")
cat("\nFichiers produits :\n")
cat("- data/bitcoin_5ans.csv\n")
cat("- data/statistiques_descriptives.csv\n")
cat("- data/resume_annuel.csv\n")
cat("- data/resultats_regression.csv\n")
cat("- figures/*.png\n")
cat("- poster/resultats_poster.tex\n")
cat("============================================\n")

# Important : la volatilite historique mesuree ici est descriptive.
# Elle ne garantit pas la volatilite future et ne constitue pas
# une recommandation d'investissement.
