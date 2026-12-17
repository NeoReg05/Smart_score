# SmartScore — Scoring interactif par arbre de décision

Application **Shiny** et moteur **R** permettant de construire, élaguer et explorer de façon interactive des arbres de décision binaires (`rpart`), sous forme de questionnaire guidé pas à pas avec visualisation dynamique du parcours.

## Accéder à l'application en ligne
- **URL publique :** https://tinyurl.com/smart-score

---

## Contenu du dépôt
- **`app.R`** : interface web Shiny qui pilote le moteur `SmartScore.R` sans le modifier.
- **`SmartScore.R`** : moteur R autonome (utilisable aussi directement en console RStudio via `smart_score()`).
- **`manifest.json`** : dépendances R utilisées pour le déploiement sur **Posit Connect Cloud**.

---

## Fonctionnalités principales

### 1. Données et préparation
- **4 jeux de données intégrés** dans l'interface :
  - `iris` (2 classes : hors *setosa*)
  - `ptitanic` (package `rpart.plot`)
  - `GermanCredit` (package `caret`)
  - `mtcars` (transmission `am` : Automatique / Manuelle)
- **Import CSV dynamique** (prioritaire sur l'exemple) avec détection automatique du séparateur (`,` ou `;`), du séparateur décimal, de l'encodage `UTF-8-BOM` et des valeurs manquantes (`""`, `"NA"`, `"N/A"`, `"null"`, `"?"`).
- **Bouton d'effacement dédié** (`✕ Effacer CSV`) pour revenir proprement aux bases d'exemple.
- **Audit automatique** (`analyser_donnees()`) : vérification d'une cible strictement binaire, suppression des lignes à cible manquante, typage des prédicteurs (`numerique`, `binaire`, `choix_multiple`) et exclusion des variables entièrement manquantes ou non finies.

### 2. Trois méthodes de construction de l'arbre
1. **Arbre optimal — Règle du 1-SE** (`optimal`) : construction d'un arbre maximal (`cp = 1e-11`, graine fixe `set.seed(123)`), puis élagage au premier `CP` dont `xerror <= min(xerror) + xstd`. Dans `app.R`, le panneau **Calcul du 1-SE** affiche l'arbre initial zoomable, la table `cptable` complète et le détail du seuil retenu.
2. **Nombre maximum de questions** (`nb_questions`) : profondeur limitée entre `1` et `30` (`maxdepth`).
3. **Seuil de pureté** (`purete`) : élagage via `snip.rpart()` dès que la pureté d'un nœud atteint le seuil choisi dans `]0.5 ; 1]`.

### 3. Questionnaire interactif et visualisation
- **Questions formulées automatiquement** (`formuler_question()`) avec prise en charge de libellés personnalisés.
- **Gestion des valeurs manquantes (`NA`) et des réponses inconnues** (`jsp`, `nsp`, `na`, *« Je ne sais pas »*) : utilisation automatique des **règles suppléantes** (*surrogate splits*) apprises par `rpart`, ou arrêt propre au nœud courant si aucun suppléant n'est exploitable.
- **Navigation complète** : bouton **Retour** à la question précédente, confirmation pour les valeurs numériques hors plage observée, et bouton **Nouvel individu**.
- **Visualisation interactive dans `app.R`** :
  - Arbre HTML/CSS dynamique avec mise en évidence du **nœud actuel** (orange) et du **chemin suivi** (bleu).
  - Barre d'outils de zoom (`Arbre entier`, `−`, `+`, `Nœud actif`).
  - Historique détaillé (*Pourquoi ce chemin ?*) et jauges de probabilités finales par classe.

---

## Utilisation en local (RStudio)

### Prérequis
```r
install.packages(c("shiny", "rpart", "rpart.plot", "caret"))
