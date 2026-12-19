# Page web interactive de l'agrégateur : plan d'implémentation

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Une page bilingue www.flavienganter.com/presidentielle-2027/ qui dessine en D3 les deux graphiques de l'agrégateur à partir d'un JSON exporté par le script R.

**Architecture:** `poll_aggregator_2027.R` écrit `web/estimates.json` (dépôt des sondages). La page statique du site (Jekyll, sans build) lit ce fichier sur raw.githubusercontent.com et dessine les graphiques en SVG avec D3 v7 chargé depuis un CDN.

**Tech Stack:** R (jsonlite), HTML/CSS/JS sans build, D3 v7 (https://cdn.jsdelivr.net/npm/d3@7).

**Spec:** `docs/superpowers/specs/2026-12-19-page-web-interactive-design.md`

## Global Constraints

- Dépôt des sondages : `/Users/flavienganter/Documents/Polls Présidentielle 2027` ; dépôt du site : `/Users/flavienganter/Documents/Career/Academic Website` (hors du dossier de travail : écrire avec les outils d'édition, pas avec des commandes shell).
- Adresse des données : `https://raw.githubusercontent.com/flavienganter/polls-2027-election/main/web/estimates.json`.
- Style : variables de `css/style.css` (`--paper #FCFBF7`, `--ink`, `--ink-soft`, `--ink-faint`, `--line`, `--line-soft`, `--accent #B51A1A`, `--serif` Newsreader, `--mono` Unica One, `--maxw 760px`).
- Couleurs des candidats : `party_colors` du script R, sans changement.
- Valeurs affichées en format français en FR (`31,2 %`) et anglais en EN (`31.2%`), une décimale.
- Bascule de langue : attribut `lang` sur `<html>`, classes `.en` / `.fr`, choix gardé dans `localStorage` (clé `lang`), comme la page d'accueil.
- Rien n'est commité ni poussé sans l'accord de l'utilisateur.

## Review Focus

- Candidat qui n'a pas de série au début de la période (Lisnard, Villepin, Riner commencent plus tard) : la courbe démarre à sa première date, sans trait vers zéro.
- Écran étroit (375 px) : étiquettes de fin de courbe et infobulles restent lisibles et dans le cadre.
- Écran tactile : un toucher remplace le survol ; toucher ailleurs annule la mise en évidence.
- Échec du chargement du JSON (hors ligne, fichier absent) : message court à la place des graphiques, pas de page vide.
- Changement de langue après le dessin : axes, mois et infobulles changent de langue sans recharger.

---

### Task 1: Export JSON depuis R

**Files:**
- Modify: `poll_aggregator_2027.R` (fin de la section des graphiques, après `save_graph(inst_plot, ...)`)
- Create: `web/estimates.json` (produit par le script)
- Test: `tests/test_web_export.R`

**Interfaces:**
- Produces: `web/estimates.json` de la forme
  `{"meta": {"last_poll": "YYYY-MM-DD", "updated": "YYYY-MM-DD", "houses": [..], "scenario": {"fr": "...", "en": "..."}}, "candidates": [{"id": 9, "name": "Marine Le Pen", "short": "Le Pen", "color": "#1B2A4A", "series": {"date": [..], "median": [..], "lo50": [..], "hi50": [..], "lo80": [..], "hi80": [..], "lo90": [..], "hi90": [..], "lo95": [..], "hi95": [..]}}]}`
  ; valeurs en points de pourcentage arrondies à 0,1 ; candidats triés par médiane décroissante au dernier jour ; séries en colonnes (une liste par champ) pour limiter la taille.

- [ ] **Step 1: Write the failing test** `tests/test_web_export.R` : lit `web/estimates.json` et les `model_output/model_aggregator_*.rds` (candidats sauf 4) ; vérifie 13 candidats, que la dernière médiane de chaque candidat égale `round(median(dernière colonne prob) * 100, 1)`, que `lo95 <= lo90 <= lo80 <= lo50 <= median <= hi50 <= hi80 <= hi90 <= hi95` partout, que toutes les séries finissent à `meta.last_poll`, et que le fichier pèse moins de 500 ko.
- [ ] **Step 2: Run it** : `Rscript tests/test_web_export.R` → échec (fichier absent).
- [ ] **Step 3: Implement** le bloc d'export avec `jsonlite::write_json(..., auto_unbox = TRUE, digits = NA)` à partir de `plot_spline_estimates` (multiplié par 100), `party_colors`, `candidate_labels`, `last_date` ; texte du scénario en FR repris de `source_text`, et sa traduction EN.
- [ ] **Step 4: Regénérer sans réestimer** : exécuter le script sans la section MODEL (comme pour les graphiques), puis `Rscript tests/test_web_export.R` → tous les tests passent.
- [ ] **Step 5: Commit** (avec l'accord de l'utilisateur) : `poll_aggregator_2027.R`, `web/estimates.json`, `tests/test_web_export.R`.

### Task 2: Page, en-tête, bascule de langue et note méthodologique

**Files:**
- Create: `presidentielle-2027/index.html`, `presidentielle-2027/page.css`, `presidentielle-2027/page.js` (dépôt du site)

**Interfaces:**
- Consumes: `css/style.css` du site (lien `../css/style.css`).
- Produces: dans `index.html`, deux conteneurs vides `<figure id="chart-latest">` et `<figure id="chart-evolution">`, un `<p id="data-status">` ; dans `page.js`, `setLanguage(l)` qui émet l'événement `window` `langchange`, et `loadEstimates(): Promise<Data>` (fetch de l'adresse des données, rejet si statut non 200).

- [ ] **Step 1:** Écrire `index.html` : même `<head>` que l'accueil (polices, favicons, `../css/style.css`, script de langue avant affichage), barre du haut avec le nom visible en permanence (lien vers `/`), lien « Accueil / Home », bascule EN/FR ; dans `main.wrap` : titre, phrase d'introduction, les deux figures avec leurs titres, la note méthodologique (texte ci-dessous, en FR et EN), source et date de mise à jour (remplies depuis `meta`).
- [ ] **Step 2:** Texte de la note (FR, à faire valider ; version EN équivalente) : « Ces estimations agrègent tous les sondages d'intentions de vote publiés depuis février 2026, à partir des notices de la Commission des sondages. Le modèle, bayésien et estimé avec Stan, s'inspire de Heidemanns, Gelman et Morris (2020). Pour chaque candidat, il suit une tendance qui évolue de semaine en semaine et tient compte des écarts propres à chaque institut et à chaque sondage, de l'arrondi des résultats publiés et du scénario testé. Les résultats décrivent l'état de l'opinion à une date donnée : ce ne sont pas des prévisions. Le code, les données et le détail du modèle sont sur GitHub. »
- [ ] **Step 3:** `page.css` : styles propres à la page (figures, infobulle, légende), uniquement avec les variables du site.
- [ ] **Step 4: Verify** : servir le dossier du site localement (configuration `.claude/launch.json` avec `python3 -m http.server`), ouvrir `/presidentielle-2027/`, vérifier la bascule FR/EN, l'absence d'erreur console, et le message de `data-status` quand l'adresse des données est fausse.

### Task 3: Graphique de l'estimation actuelle

**Files:**
- Create: `presidentielle-2027/chart-latest.js`

**Interfaces:**
- Consumes: `Data` (Task 1), `#chart-latest`, événement `langchange` (Task 2).
- Produces: `drawLatest(el, data, lang)`.

- [ ] **Step 1:** Implémenter : une ligne par candidat (ordre du JSON), nom à gauche, quatre bandes empilées teintées de la couleur du candidat (même opacités que R : 0,22 / 0,40 / 0,60 / 0,85), point de la médiane, valeur à droite ; axe des x de 0 à 40 avec grille fine ; légende des intervalles sous l'axe, alignée à droite. Survol ou toucher d'une ligne : les autres passent à 25 % d'opacité, infobulle avec médiane et quatre intervalles. Redessin sur `resize` et `langchange`.
- [ ] **Step 2: Verify** : dans le navigateur, comparer les valeurs affichées de trois candidats avec le JSON et avec `polls_france27_latest.png` ; tester à 375 px et 1280 px.

### Task 4: Graphique d'évolution

**Files:**
- Create: `presidentielle-2027/chart-evolution.js`

**Interfaces:**
- Consumes: `Data`, `#chart-evolution`, `langchange`.
- Produces: `drawEvolution(el, data, lang)`.

- [ ] **Step 1:** Implémenter : une courbe par candidat (médiane), démarrant à sa première date ; axe des mois (format selon la langue), grille horizontale tous les 10 points ; étiquettes de fin de courbe (nom court + valeur) écartées pour ne pas se chevaucher (relaxation verticale, comme `evo_labels` dans R) ; ligne verticale « Dernier sondage ». Survol d'une courbe ou de son étiquette : bande 90 % de ce candidat affichée, autres courbes en gris `--line`. Survol de la zone : ligne verticale qui suit la souris et infobulle avec la date et les valeurs du jour (candidats triés par valeur). Toucher : même chose ; toucher hors du graphique annule.
- [ ] **Step 2: Verify** : comparer avec `polls_france27_evolution.png` (allure et valeurs finales) ; vérifier Lisnard et Riner (début tardif), 375 px, FR/EN.

### Task 5: Vérification finale et mise en ligne

- [ ] **Step 1:** Passer la page complète en revue dans le navigateur (FR/EN, desktop/mobile, console sans erreur, chargement depuis raw.githubusercontent.com une fois `web/estimates.json` poussé).
- [ ] **Step 2:** Ajouter au README du dépôt des sondages une ligne avec le lien vers la page.
- [ ] **Step 3:** Commits dans les deux dépôts, avec l'accord de l'utilisateur ; l'utilisateur pousse.
