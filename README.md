# Bitcoin sous pression : évolution du prix et de la volatilité

Analyse exploratoire du prix et de la volatilité du Bitcoin (BTC/USDT) sur cinq ans, à partir des données journalières de l'API publique de Binance.

## Organisation du dépôt

- `R/` : script R qui télécharge les données, les nettoie et produit les résultats et les figures.
- `data/` : données utilisées dans le projet.
- `figures/` : graphiques générés (prix, distribution des rendements, volatilité, volume et amplitude des rendements).
- `poster/` : poster A0 de présentation du projet (code LaTeX et PDF).

## Reproduire l'analyse

1. Ouvrir `R/analyse_bitcoin.R` dans RStudio ou Visual Studio Code.
2. Installer les packages indiqués au début du script.
3. Exécuter le script : il produit les résultats et enregistre les figures dans `figures/`.

## Source des données

API publique Binance Spot, paire BTC/USDT, bougies journalières (endpoint `/api/v3/klines`).

## Outils utilisés

R, Git, GitHub, Visual Studio Code, LaTeX (Overleaf).

## Auteur

Yassine Chaabani, 1ère année Ingénieurs en Statistique.
