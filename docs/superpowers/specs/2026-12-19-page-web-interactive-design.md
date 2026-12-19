# Page web interactive de l'agrégateur (présidentielle 2027)

## Intention

Publier sur www.flavienganter.com une page qui montre les deux graphiques de l'agrégateur (évolution depuis février 2026 et estimation actuelle) sous forme de graphiques interactifs intégrés au site, et non d'images. La page doit avoir l'air professionnelle et faire partie du site, dans l'esprit de jimsfilms.nyc : des graphiques dessinés dans la page, avec la typographie du site, sans habillage de widget, et des valeurs qui apparaissent au survol. Une courte note explique l'idée du modèle et renvoie au dépôt GitHub pour les détails.

## Objectifs

- Deux graphiques en SVG dessinés avec D3, dans le style du site (fond papier, Newsreader, Unica One, filets fins).
- Graphique d'évolution : au survol d'une courbe, son intervalle de crédibilité apparaît et les autres courbes passent en gris clair ; une ligne verticale suit la souris et affiche la date et les valeurs du jour.
- Graphique de l'estimation actuelle : au survol d'une ligne, une infobulle donne la médiane et les quatre intervalles (50, 80, 90 et 95 %) ; les autres lignes s'estompent.
- Page bilingue, avec la même bascule EN/FR que la page d'accueil.
- Une note méthodologique de quelques lignes, avec un lien vers https://github.com/flavienganter/polls-2027-election.
- Aucune étape de plus lors des mises à jour : pousser le dépôt des sondages suffit pour que la page se mette à jour.

## Non-objectifs

- Pas de second tour, pas de points de sondages individuels, pas de sélecteur de scénario.
- Pas de refonte de la page d'accueil.
- Les graphiques PNG et PDF restent produits par R comme aujourd'hui (README du dépôt).

## Ce qui ferait échouer le projet

- Un rendu qui ressemble à un widget générique (barre d'outils, polices par défaut, cadre).
- Des chiffres qui diffèrent de ceux des graphiques R.
- Une page qui oblige à modifier le site à chaque update.

## Contraintes

- Le site est un site GitHub Pages traité par Jekyll (dépôt flavienganter.github.io, dossier local `Documents/Career/Academic Website`) : HTML, CSS et JavaScript statiques, sans outil de build.
- Les styles existants sont dans `css/style.css` (variables `--paper`, `--ink`, `--line`, `--accent`, `--serif`, `--mono`, largeur de colonne 760 px) et la bascule de langue dans `js/main.js`.
- L'utilisateur pousse lui-même les deux dépôts.

## Approches envisagées

- **SVG écrit à la main avec D3 (retenue par l'utilisateur).** Contrôle complet de l'aspect et des interactions, poids faible (D3 seul, environ 90 ko). C'est la plus longue à écrire, mais la seule qui donne un rendu vraiment intégré.
- **Bibliothèque de graphiques (Observable Plot, Vega-Lite).** Plus rapide à écrire, mais elle impose son style et ses infobulles, et l'effet « les autres en gris » coûte autant qu'en D3.
- **Graphiques interactifs générés depuis R (plotly, ggiraph).** R serait la seule source, mais le fichier serait lourd et ressemblerait à un widget collé dans la page.

## Conception

### Données (dépôt des sondages)

`poll_aggregator_2027.R` écrit, à la fin de la section des graphiques, un fichier `web/estimates.json` à partir de `plot_spline_estimates` et `latest`, déjà calculés :

- `meta` : date du dernier sondage, date de mise à jour, liste des instituts, scénario de référence (texte FR et EN).
- `candidates` : pour chaque candidat, l'identifiant, le nom complet, le nom court, la couleur (`party_colors`), et la série quotidienne (date, médiane, bornes 50/80/90/95 %), arrondie à 0,1 point.

Le fichier pèse quelques centaines de kilo-octets au plus. La page le lit sur `https://raw.githubusercontent.com/flavienganter/polls-2027-election/main/web/estimates.json` (accès autorisé depuis un autre domaine, cache de quelques minutes).

### Page (dépôt du site)

- Nouveau dossier `presidentielle-2027/` avec `index.html`, `charts.js` et `charts.css` ; adresse : www.flavienganter.com/presidentielle-2027/.
- En-tête et pied repris de la page d'accueil : barre du haut avec le nom (lien vers l'accueil), bascule EN/FR, même feuille `css/style.css`.
- Ordre de la page : titre, une phrase d'introduction, graphique de l'estimation actuelle, graphique d'évolution, note méthodologique, source et date de mise à jour.
- Couleurs des candidats : les mêmes que dans les graphiques R, pour rester cohérent avec le README.
- Les graphiques prennent la largeur de la colonne et se redessinent au redimensionnement. Sur écran tactile, le survol devient un toucher.
- Les textes des graphiques (axes, infobulles) suivent la langue choisie.

### Note méthodologique (à valider sur le texte)

Quatre à six phrases : agrégation de tous les sondages publiés depuis février 2026 (notices de la Commission des sondages) ; modèle bayésien inspiré de Heidemanns, Gelman et Morris (2020), estimé avec Stan, candidat par candidat ; tendance hebdomadaire lissée, effets d'institut et de sondage, prise en compte de l'arrondi des résultats publiés et des scénarios testés ; ce sont des estimations de l'état de l'opinion, pas des prévisions ; lien vers le dépôt pour le détail.

## Laissé au développeur

- Le détail des marges, des tailles de police et des animations, dans le respect des variables du site.
- La position des étiquettes de fin de courbe (éviter les chevauchements comme le fait le script R).
- Le message affiché si le fichier de données ne se charge pas.
