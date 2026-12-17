# SmartScore
# Placer app.R et SmartScore.R (version standard) ensemble
# Dans RStudio ouvrir app.R puis Run App
# Installation initiale : install.packages(c("shiny", "rpart"))
library(shiny)
library(rpart.plot)
library(caret)
source("SmartScore.R", local = TRUE, encoding = "UTF-8")

# Conserver les étapes de sélection pour expliquer la règle du 1-SE.
selection_1se <- function(base) {
  set.seed(123)
  initial <- rpart(reformulate(".", response = as.name(base$cible)),
                   data = base$donnees, method = "class",
                   control = rpart.control(cp = 1e-11))
  tab <- initial$cptable
  if (!all(c("xerror", "xstd") %in% colnames(tab))) {
    return(list(initial = initial, final = initial, table = tab))
  }
  minimum <- which.min(tab[, "xerror"])
  seuil <- tab[minimum, "xerror"] + tab[minimum, "xstd"]
  choix <- which(tab[, "xerror"] <= seuil)[1]
  final <- prune(initial, cp = tab[choix, "CP"])
  list(initial = initial, final = final, table = tab, minimum = minimum,
       seuil = seuil, choix = choix)
}

details_1se <- function(selection, classes, cible) {
  tab <- selection$table
  initial <- selection$initial
  bilan <- sprintf("Arbre initial (%d divisions) → arbre retenu (%d divisions)",
                   sum(initial$frame$var != "<leaf>"), sum(selection$final$frame$var != "<leaf>"))
  if (is.null(selection$choix)) return(p(bilan, " · Aucune comparaison disponible."))
  i <- selection$minimum
  j <- selection$choix
  nombre <- function(x) format(x, digits = 7, decimal.mark = ",", trim = TRUE)
  lignes <- lapply(seq_len(nrow(tab)), function(k) {
    tags$tr(style = if (k == j) "background:#d8f4ec;font-weight:bold",
            tags$td(nombre(tab[k, "CP"])), tags$td(tab[k, "nsplit"]),
            tags$td(nombre(tab[k, "xerror"])), tags$td(nombre(tab[k, "xstd"])),
            tags$td(if (k == j) "Retenu" else if (k == i) "Minimum" else ""))
  })
  tagList(h3("Calcul du 1-SE"), strong(bilan),
          h3("1. Arbre maximal avant élagage"),
          p("CP de départ très faible (10⁻¹¹). Cliquez sur le dessin pour agrandir ou réduire la vue."),
          div(class = "defile initial", style = "max-height:42vh;cursor:zoom-in",
              dessiner_arbre(initial, 1, classes, regles_arbre(initial), cible, apercu = TRUE)),
          h3("2. Choix du CP"),
          p(sprintf("Seuil = erreur relative minimale + son erreur standard = %s + %s ≈ %s.",
                    nombre(tab[i, "xerror"]), nombre(tab[i, "xstd"]), nombre(selection$seuil))),
          div(style = "overflow:auto", tags$table(class = "table",
                                                  tags$thead(tags$tr(lapply(c("CP", "Divisions", "xerror", "xstd", "Choix"), tags$th))),
                                                  tags$tbody(lignes))),
          h3("3. Arbre retenu après élagage"),
          p(sprintf("La première ligne dont xerror ne dépasse pas le seuil donne CP = %s. Le questionnaire utilise cet arbre élagué.",
                    nombre(tab[j, "CP"]))), hr())
}

# Les séparations principales précèdent leurs concurrentes et substituts.
regles_arbre <- function(arbre, substitutions = list()) {
  cadre <- arbre$frame
  ids <- as.numeric(rownames(cadre))
  regles <- list()
  ligne <- 1L
  for (i in which(cadre$var != "<leaf>")) {
    alternative <- substitutions[[as.character(ids[i])]]
    rang <- if (is.null(alternative)) ligne else alternative
    variable <- rownames(arbre$splits)[rang]
    division <- arbre$splits[rang, ]
    index <- division["index"]
    sens <- division["ncat"]
    if (abs(sens) == 1) {
      seuil <- format(index, digits = 15, trim = TRUE, decimal.mark = ",")
      conditions <- paste(if (sens < 0) c("<", "≥") else c("≥", "<"), seuil)
    } else {
      niveaux <- attr(arbre, "xlevels")[[variable]]
      codes <- arbre$csplit[index, seq_along(niveaux)]
      conditions <- vapply(c(1, 3), function(code) {
        paste(niveaux[which(codes == code)], collapse = " ou ")
      }, character(1))
    }
    for (j in 1:2) {
      enfant <- as.character(2 * ids[i] + j - 1)
      regles[[enfant]] <- list(variable = variable, condition = conditions[j],
                               direction = c("gauche", "droite")[j])
    }
    ligne <- ligne + 1L + cadre$ncompete[i] + cadre$nsurrogate[i]
  }
  regles
}

# Pilotage pas à pas côté Shiny sans modifier SmartScore.R
suivre_parcours_shiny <- function(arbre, base_prete, saisies, limite = Inf) {
  frame <- arbre$frame
  splits <- arbre$splits
  csplit <- arbre$csplit
  if (is.null(limite) || is.na(limite)) limite <- Inf
  
  noeuds_internes <- rownames(frame)[frame$var != "<leaf>"]
  index_splits <- numeric(length(noeuds_internes))
  names(index_splits) <- noeuds_internes
  pos <- 1L
  for (i in seq_along(noeuds_internes)) {
    index_splits[i] <- pos
    n_idx <- which(rownames(frame) == noeuds_internes[i])
    pos <- pos + 1L + frame$ncompete[n_idx] + frame$nsurrogate[n_idx]
  }
  
  evaluer_dir <- function(idx_sp, nom_v, val_v) {
    if (base_prete$infos[[nom_v]]$type == "numerique") {
      seuil <- splits[idx_sp, "index"]
      sens <- splits[idx_sp, "ncat"]
      return(if (sens < 0) (val_v < seuil) else (val_v >= seuil))
    } else {
      niveaux <- attr(arbre, "xlevels")[[nom_v]]
      pos_mod <- match(as.character(val_v), niveaux)
      if (is.na(pos_mod)) return(NA)
      code <- csplit[as.integer(splits[idx_sp, "index"]), pos_mod]
      if (is.na(code) || !(code %in% c(1, 3))) return(NA)
      return(code == 1)
    }
  }
  
  noeud <- 1L
  attente <- NULL
  substitutions <- list()
  motif_limite <- FALSE
  
  while (frame[as.character(noeud), "var"] != "<leaf>") {
    nom_var <- as.character(frame[as.character(noeud), "var"])
    ligne_sp <- index_splits[as.character(noeud)]
    
    if (!nom_var %in% names(saisies)) {
      if (length(saisies) >= limite) {
        motif_limite <- TRUE
        break
      }
      attente <- nom_var
      break
    }
    
    val <- saisies[[nom_var]]
    va_a_gauche <- NULL
    
    if (is.na(val)) {
      n_comp <- frame[as.character(noeud), "ncompete"]
      n_surr <- frame[as.character(noeud), "nsurrogate"]
      suppleant_ok <- FALSE
      
      if (n_surr > 0L) {
        for (idx_s in (ligne_sp + 1L + n_comp):(ligne_sp + n_comp + n_surr)) {
          var_s <- rownames(splits)[idx_s]
          if (!var_s %in% names(base_prete$infos)) next
          
          if (!var_s %in% names(saisies)) {
            if (length(saisies) >= limite) next
            attente <- var_s
            substitutions[[as.character(noeud)]] <- idx_s
            break
          }
          
          if (!is.na(saisies[[var_s]])) {
            dir_s <- evaluer_dir(idx_s, var_s, saisies[[var_s]])
            if (!is.na(dir_s)) {
              va_a_gauche <- dir_s
              substitutions[[as.character(noeud)]] <- idx_s
              suppleant_ok <- TRUE
              break
            }
          }
        }
      }
      if (!is.null(attente) || !suppleant_ok) break
    } else {
      va_a_gauche <- evaluer_dir(ligne_sp, nom_var, val)
      if (is.na(va_a_gauche)) break
    }
    
    noeud <- if (va_a_gauche) (2L * noeud) else (2L * noeud + 1L)
  }
  
  # Appel standard à la fonction d'origine de SmartScore.R
  res <- lancer_questionnaire(arbre, base_prete, saisies, interactif = FALSE, afficher = FALSE)
  res$noeud <- noeud
  res$attente <- attente
  res$substitutions <- substitutions
  res$motif_limite <- motif_limite
  res
}

# Une colonne par feuille. Chaque parent se situe entre ses deux enfants.
dessiner_arbre <- function(arbre, courant, classes, regles, cible, apercu = FALSE) {
  cadre <- arbre$frame
  ids <- as.numeric(rownames(cadre))
  x <- numeric(length(ids))
  feuilles <- cadre$var == "<leaf>"
  x[feuilles] <- seq_len(sum(feuilles))
  for (i in rev(which(!feuilles))) {
    enfants <- match(2 * ids[i] + 0:1, ids)
    x[i] <- mean(x[enfants])
  }
  y <- floor(log2(ids))
  chemin <- courant
  while (courant > 1) {
    courant <- courant %/% 2
    chemin <- c(courant, chemin)
  }
  actif <- tail(chemin, 1)
  noeuds <- lapply(seq_along(ids), function(i) {
    id <- ids[i]
    position <- sprintf("left:%.2fpx;top:%dpx;", 154 * (x[i] - 1) + 8, 140 * y[i] + 12)
    etat <- if (id == actif) "actuel" else if (id %in% chemin) "passe" else ""
    titre <- if (feuilles[i]) paste(cible, "=", classes[cadre$yval[i]]) else gsub("_", " ", regles[[as.character(2 * id)]]$variable)
    div(class = paste("noeud", etat), style = position, title = titre,
        tags$small(sprintf("N° %.0f · %d obs.", id, cadre$n[i])),
        tags$strong(titre))
  })
  etiquettes <- lapply(which(ids != 1), function(i) {
    condition <- regles[[as.character(ids[i])]]$condition
    position <- sprintf("left:%.2fpx;top:%dpx;", 154 * (x[i] - 1) + 9, 140 * y[i] - 21)
    div(class = if (ids[i] %in% chemin) "condition-arbre prise" else "condition-arbre",
        style = position, title = condition, condition)
  })
  liens <- lapply(which(ids != 1), function(i) {
    parent <- match(ids[i] %/% 2, ids)
    gauche <- x[i] < x[parent]
    style <- sprintf("left:%.2fpx;top:%dpx;width:%.2fpx;",
                     78 + 154 * (min(x[i], x[parent]) - 1),
                     140 * y[i] - 64, 154 * abs(x[i] - x[parent]))
    div(class = paste("branche", if (gauche) "gauche" else "droite",
                      if (ids[i] %in% chemin) "suivie" else ""), style = style)
  })
  if (apercu) {
    return(div(class = "arbre", style = sprintf("position:relative;width:%dpx;height:%dpx;",
                                                154 * sum(feuilles), 140 * (1 + max(y))), liens, etiquettes, noeuds))
  }
  tagList(
    div(class = "outils",
        tags$button(type = "button", class = "btn btn-default", id = "ajuster", "Arbre entier"),
        tags$button(type = "button", class = "btn btn-default", id = "moins",
                    `aria-label` = "Dézoomer", "−"),
        tags$span(id = "niveau", class = "muted"),
        tags$button(type = "button", class = "btn btn-default", id = "plus",
                    `aria-label` = "Zoomer", "+"),
        tags$button(type = "button", class = "btn btn-default", id = "centrer", "Nœud actif")),
    div(class = "defile", div(class = "surface", div(class = "arbre",
                                                     style = sprintf("width:%dpx;height:%dpx;", 154 * sum(feuilles), 140 * (1 + max(y))),
                                                     liens, etiquettes, noeuds)))
  )
}

# Le conteneur permanent conserve le choix de zoom entre deux réponses.
zoom_arbre <- "
document.addEventListener('DOMContentLoaded', function () {
  function ajusterInitial() {
    const vue = document.querySelector('#calcul .initial');
    if (!vue || !vue.clientWidth) return;
    const dessin = vue.querySelector('.arbre');
    const rapport = Math.min(1, (vue.clientWidth - 2) / dessin.offsetWidth,
                             window.innerHeight * 0.41 / dessin.offsetHeight);
    dessin.style.zoom = vue.classList.contains('grand') ? 1 : rapport;
    vue.style.cursor = vue.classList.contains('grand') ? 'zoom-out' : 'zoom-in';
  }
  new MutationObserver(ajusterInitial).observe(document.getElementById('calcul'), {childList:true, subtree:true});
  window.addEventListener('resize', ajusterInitial);
  document.getElementById('calcul').addEventListener('click', function(event) {
    const vue = event.target.closest('.initial');
    if (vue) {
      vue.classList.toggle('grand');
      ajusterInitial();
    }
  });
  const panneau = document.getElementById('graphe');
  let zoom = null;
  let taille = 1;

  function dessiner() {
    const arbre = panneau.querySelector('.arbre');
    if (!arbre) {
      zoom = null;
      return;
    }
    const vue = panneau.querySelector('.defile');
    if (!vue.clientWidth) return;
    const surface = arbre.parentElement;
    const largeur = arbre.offsetWidth;
    const hauteur = arbre.offsetHeight;
    const ajustement = Math.min(1, (vue.offsetWidth - 2) / largeur,
                                parseFloat(getComputedStyle(vue).maxHeight) / hauteur);
    taille = zoom === null ? ajustement : Math.max(ajustement, zoom);
    arbre.style.transform = 'scale(' + taille + ')';
    surface.style.width = Math.floor(largeur * taille) + 'px';
    surface.style.height = Math.floor(hauteur * taille) + 'px';
    panneau.querySelector('#niveau').textContent = Math.round(100 * taille) + ' %';
    panneau.querySelector('#moins').disabled = taille <= ajustement;
    panneau.querySelector('#plus').disabled = taille >= 2;
    const actif = arbre.querySelector('.actuel');
    vue.scrollLeft = (actif.offsetLeft + actif.offsetWidth / 2) * taille - vue.clientWidth / 2;
    vue.scrollTop = (actif.offsetTop + actif.offsetHeight / 2) * taille - vue.clientHeight / 2;
  }

  panneau.addEventListener('click', function (event) {
    switch (event.target.id) {
      case 'ajuster': zoom = null; break;
      case 'moins': zoom = taille / 1.4; break;
      case 'plus': zoom = Math.min(2, taille * 1.4); break;
      case 'centrer': zoom = Math.max(1, taille); break;
      default: return;
    }
    dessiner();
  });
  document.getElementById('entrainer').addEventListener('click', function () { zoom = null; });
  new MutationObserver(dessiner).observe(panneau, { childList: true });
  new ResizeObserver(dessiner).observe(panneau);
  window.addEventListener('resize', dessiner);
  dessiner();
});
"

ui <- fluidPage(
  tags$head(tags$title("SmartScore"), tags$script(HTML(zoom_arbre)), tags$style(HTML("
    body{background:#f3f5fa;color:#1a2843;font:15px/1.5 'Segoe UI',system-ui,sans-serif}
    .page{max-width:1510px;margin:auto;padding:0 16px 32px}
    .bandeau{display:flex;align-items:center;gap:12px;padding:22px 0}
    .logo{width:40px;height:40px;border-radius:12px;background:
      radial-gradient(circle at 50% 29%,white 3px,transparent 4px),
      radial-gradient(circle at 29% 70%,white 3px,transparent 4px),
      radial-gradient(circle at 71% 70%,white 3px,transparent 4px),
      linear-gradient(140deg,#6658dc,#4133a4);position:relative}
    .logo:after{content:'';position:absolute;left:13px;top:15px;width:14px;height:14px;
      border-left:2px solid white;border-top:2px solid white;transform:rotate(45deg)}
    h1{font-weight:800;letter-spacing:-1.1px;font-size:27px;margin:0}
    .bandeau span{color:#586681;border-left:1px solid #cbd2e3;padding-left:14px}
    h2,h3{font-size:20px;font-weight:700;line-height:1.3;margin:0 0 14px;letter-spacing:-.4px}
    h3,#historique h2{font-size:17px}
    .carte{background:white;border:1px solid #e1e6f0;border-radius:19px;padding:22px;
      margin-bottom:20px;box-shadow:0 4px 12px #23386706}
    .reglages{display:flex;align-items:flex-start;gap:14px;flex-wrap:wrap}
    .reglages>*{flex:1 1 170px;min-width:0}
    .reglages>.form-group{flex:1.4 1 230px}
    .reglages .shiny-input-container,.reglages .selectize-control{width:100%;margin:0}
    .reglages .condition{flex:0 1 106px}
    .btn,.form-control,.selectize-input{border-radius:9px;border-color:#d6ddec;
      box-shadow:none;padding:10px 12px;height:42px;font-size:14px;color:#243654}
    .btn{font-weight:600;background:#fff}
    .btn:hover{background:#f2f1ff;border-color:#aba6eb}
    .btn-primary,.btn-primary:hover,.btn-primary:focus{background:#5144c9;border-color:#5144c9;color:white}
    .btn-primary:hover{background:#3e31aa}
    .reglages>.btn{margin-top:25px;flex:0 0 auto;padding:9px 22px}
    label{color:#475673;font-weight:600;font-size:13px}
    .actions{display:flex;gap:8px;flex-wrap:wrap;margin:16px 0 10px}
    .actions .btn-primary{flex:1}
    .muted,small{color:#566780;font-size:14px}
    #resume{font-size:13px;margin-top:10px;overflow-wrap:anywhere}
    #fiche h2{font-size:22px;overflow-wrap:anywhere}
    .etape{color:#493ab6;font-size:13px;font-weight:700;margin-bottom:12px;
      display:inline-block;background:#efedff;padding:5px 11px;border-radius:16px}
    #inconnu{color:#5144c9;display:block;text-align:center;font-size:14px}
    #historique .ligne{border-left:3px solid #7da7e7;padding:3px 12px;margin:12px 0;border-bottom:0}
    .outils,.legende{display:flex;gap:8px;flex-wrap:wrap;align-items:center;margin:12px 0}
    .legende{gap:16px;color:#526481;font-size:13px}
    .repere:before{content:'';display:inline-block;width:10px;height:10px;border-radius:3px;margin-right:6px}
    .ici:before{background:#f4a339}.bleu:before{background:#4687d8}
    .outils .btn{padding:6px 11px;height:35px;font-size:13px}
    #niveau{min-width:48px;text-align:center}
    #graphe>.defile{border-radius:12px;background:radial-gradient(#dee4f0 .9px,transparent 1px) 0 0/16px 16px,#f8faff}
    details{background:#f5f4ff;padding:14px;border-radius:12px;margin-bottom:15px}
    summary{cursor:pointer;color:#493ab6;font-weight:600}
    details h3{margin:18px 0 7px}
    .stat{display:flex;justify-content:space-between;align-items:center;margin-top:13px}
    .jauge{height:8px;background:#eef1f8;border-radius:8px;margin:6px 0 12px;overflow:hidden}
    .jauge div{height:100%;background:#9aaac6;border-radius:8px}
    .jauge .majoritaire{background:#5144c9}
    .aide{font-size:13px;margin:10px 0 0;color:#586681}
    @media(max-width:767px){.page{padding:0}.bandeau span{display:none}.carte{padding:15px}
      .reglages>.btn{margin-top:0;align-self:end}}
    .decision{background:#eaf3ff;color:#154f86;padding:10px 14px;border-radius:10px;
      margin:10px 0;font-weight:600;overflow-wrap:anywhere}
    .reglages .progress{display:none}
    @media(min-width:900px) and (max-width:1120px){
      .reglages{gap:10px}.reglages>*{flex-basis:134px}.reglages>.form-group{flex-basis:180px}
      .reglages>.btn{padding:9px 12px}.reglages .condition{flex-basis:90px}}
    .defile{overflow:auto;max-height:55vh}
    .surface{position:relative;overflow:hidden;margin:auto}
    .arbre{position:absolute;top:0;left:0;transform-origin:top left}
    .noeud{position:absolute;background:#f0f4f7;border:1px solid #cedbe4;border-radius:10px;
      width:140px;height:64px;text-align:center;padding:7px 4px;font-size:14px}
    .noeud strong{display:block;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}
    .noeud small{font-size:12px}
    .passe{background:#d8ebff;border-color:#4385c2}
    .actuel{background:#ffdfb4;border:2px solid #d47b14}
    .branche{position:absolute;height:76px;background:linear-gradient(#c4d2dd,#c4d2dd) center/100% 2px no-repeat}
    .branche:before,.branche:after{content:'';position:absolute;height:52%;width:2px;background:#c4d2dd}
    .gauche:before,.droite:after{right:0;top:0}
    .gauche:after,.droite:before{left:0;bottom:0}
    .droite:before{top:0;bottom:auto}.droite:after{bottom:0;top:auto}
    .suivie{background:linear-gradient(#3576b3,#3576b3) center/100% 3px no-repeat}
    .suivie:before,.suivie:after{background:#3576b3;width:3px}
    .condition-arbre{position:absolute;width:138px;text-align:center;font-size:14px;
      background:white;line-height:23px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
    .prise{color:#185d9e;font-weight:bold;background:#eaf4ff;border-radius:8px}
    .resultat{font-size:28px;font-weight:750;color:#493ab6;overflow-wrap:anywhere}
    .ligne{padding:8px 0;border-bottom:1px solid #edf1f4;overflow-wrap:anywhere}
    .form-control{border-radius:7px}.progress{height:16px;margin:5px 0}
  "))),
  div(class = "page", div(class = "bandeau", div(class = "logo"), h1("SmartScore"),
                          tags$span("Arbre et questionnaire")),
      div(class = "carte",
          div(class = "reglages",
              selectInput("exemple", "Base d’exemple",
                          c("Iris (2 classes)" = "iris",
                            "Titanic (ptitanic)" = "ptitanic",
                            "Crédit (GermanCredit)" = "germancredit",
                            "Voitures (mtcars - transmission)" = "mtcars")),
              uiOutput("csv_ui"),
              uiOutput("btn_effacer_csv"),
              uiOutput("cible_ui"),
              selectInput("methode", "Méthode",
                          c("Questions limitées" = "nb_questions", "Règle du 1-SE" = "optimal",
                            "Seuil de pureté" = "purete"), selected = "optimal"),
              conditionalPanel("input.methode == 'nb_questions'", class = "condition",
                               numericInput("limite", "Maximum", 3, 1, 30, 1)),
              conditionalPanel("input.methode == 'purete'", class = "condition",
                               numericInput("seuil", "Pureté", 0.85, 0.51, 1, 0.01)),
              actionButton("entrainer", "Créer l’arbre", class = "btn-primary")),
          textOutput("resume", container = function(...) div(class = "muted", ...))),
      fluidRow(column(4, div(class = "carte", uiOutput("fiche"), uiOutput("historique"))),
               column(8, div(class = "carte", h2("Arbre de décision"), uiOutput("calcul"), uiOutput("graphe")))))
)

server <- function(input, output, session) {
  modele <- reactiveVal(NULL)
  reponses <- reactiveVal(list())
  compteur_csv <- reactiveVal(0)
  csv_actif <- reactiveVal(NULL)
  
  output$csv_ui <- renderUI({
    compteur_csv()
    fileInput("csv", "Ou importer un CSV", accept = ".csv",
              buttonLabel = "Importer", placeholder = "Prioritaire sur l’exemple")
  })
  
  observeEvent(input$csv, {
    csv_actif(input$csv)
  })
  
  output$btn_effacer_csv <- renderUI({
    req(csv_actif())
    actionButton("effacer_csv", "✕ Effacer CSV",
                 style = "margin-top:25px; flex:0 0 auto; padding:9px 14px;")
  })
  
  observeEvent(input$effacer_csv, {
    csv_actif(NULL)
    compteur_csv(compteur_csv() + 1)
    modele(NULL)
    reponses(list())
  })
  
  donnees <- reactive({
    fichier <- csv_actif()
    if (!is.null(fichier)) {
      return(tryCatch(importer_base(fichier$datapath), error = function(e) {
        validate(need(FALSE, conditionMessage(e)))
      }))
    }
    req(input$exemple)
    switch(input$exemple,
           "iris" = droplevels(subset(iris, Species != "setosa")),
           "ptitanic" = {
             validate(need(requireNamespace("rpart.plot", quietly = TRUE),
                           "Installez le package 'rpart.plot' pour utiliser ptitanic."))
             env <- new.env()
             data("ptitanic", package = "rpart.plot", envir = env)
             env$ptitanic
           },
           "germancredit" = {
             validate(need(requireNamespace("caret", quietly = TRUE),
                           "Installez le package 'caret' pour utiliser GermanCredit."))
             env <- new.env()
             data("GermanCredit", package = "caret", envir = env)
             env$GermanCredit
           },
           "mtcars" = {
             df <- mtcars
             df$am <- factor(df$am, levels = c(0, 1), labels = c("Automatique", "Manuelle"))
             df$vs <- factor(df$vs, levels = c(0, 1), labels = c("V", "Droit"))
             df
           }
    )
  })
  
  output$cible_ui <- renderUI({
    df <- donnees()
    binaires <- names(df)[vapply(df, function(col) length(unique(na.omit(col))) == 2, logical(1))]
    validate(need(length(binaires), "Aucune cible à deux classes."))
    selectInput("cible", "Cible binaire", binaires, selected = tail(binaires, 1))
  })
  
  output$resume <- renderText({
    df <- donnees()
    fichier <- csv_actif()
    noms_ex <- c(iris = "Exemple Iris (2 classes)",
                 ptitanic = "Exemple Titanic (ptitanic)",
                 germancredit = "Exemple GermanCredit",
                 mtcars = "Exemple mtcars")
    nom <- if (is.null(fichier)) noms_ex[[input$exemple]] else fichier$name
    paste(nom, "·", nrow(df), "lignes ·", ncol(df), "colonnes")
  })
  
  # Invalider le modèle si ses paramètres changent.
  observeEvent(list(input$exemple, csv_actif(), input$cible, input$methode, input$limite, input$seuil), {
    modele(NULL)
    reponses(list())
  }, priority = 10)
  
  observeEvent(input$entrainer, {
    df <- donnees()
    req(input$cible, input$methode)
    modele(NULL)
    reponses(list())
    tryCatch({
      base <- analyser_donnees(df, input$cible)
      selection <- NULL
      limite_q <- Inf
      if (input$methode == "optimal") {
        selection <- selection_1se(base)
        arbre <- selection$final
      } else {
        arbre <- entrainer_arbre(base, input$methode, input$limite, input$seuil, afficher = FALSE)
        if (input$methode == "nb_questions") limite_q <- input$limite
      }
      modele(list(base = base, arbre = arbre, selection = selection, limite = limite_q,
                  regles = regles_arbre(arbre), classes = levels(base$donnees[[base$cible]])))
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })
  
  etat <- reactive({
    m <- req(modele())
    saisies <- reponses()
    r <- suivre_parcours_shiny(m$arbre, m$base, saisies, m$limite)
    principale <- as.character(m$arbre$frame[as.character(r$noeud), "var"])
    fini <- is.null(r$attente)
    variable <- if (fini) principale else r$attente
    suffixe <- if (variable != principale) paste0("_s", length(saisies)) else ""
    list(resultat = r, variable = variable, fini = fini, principale = principale,
         regles = regles_arbre(m$arbre, r$substitutions),
         champ = paste0("valeur_", r$noeud, suffixe), info = m$base$infos[[variable]])
  })
  
  output$fiche <- renderUI({
    if (is.null(modele())) return(tagList(h2("Questionnaire"),
                                          p("Choisissez une base d’exemple ou importez un CSV, puis cliquez sur « Créer l’arbre ».")))
    e <- etat()
    r <- e$resultat
    n <- length(reponses())
    retour <- if (n > 0) actionButton("retour", "Retour")
    if (e$fini) {
      raison <- if (nrow(modele()$arbre$frame) == 1) {
        "L’arbre se limite à la racine. Le score utilise toute la base d’apprentissage."
      } else if (e$variable != "<leaf>") {
        if (isTRUE(r$motif_limite))
          "Limite de questions atteinte. Estimation au nœud courant."
        else if (modele()$arbre$frame[as.character(r$noeud), "nsurrogate"] == 0)
          "Réponse inconnue. L’arbre n’a appris aucune question suppléante à ce nœud. Le score utilise les dossiers de ce nœud."
        else "Aucune réponse ne permet de choisir une branche. Le score utilise les dossiers de ce nœud."
      } else "Feuille atteinte."
      return(tagList(h2("Prédiction du modèle"), div(class = "resultat", paste(modele()$base$cible, "=", r$classe)),
                     p(raison), strong("Répartition au nœud atteint"), lapply(names(r$probabilites), function(cl) {
                       pourcent <- 100 * r$probabilites[cl]
                       tagList(div(class = "stat", strong(cl),
                                   sprintf("%d sur %d", r$effectifs_classes[cl], r$effectif),
                                   strong(paste0(formatC(pourcent, format = "f", digits = 1,
                                                         decimal.mark = ","), " %"))),
                               div(class = "jauge", div(class = if (cl == r$classe) "majoritaire",
                                                        style = sprintf("width:%.4f%%", pourcent))))
                     }), p(class = "muted", sprintf("%d %s · %d dossiers au nœud %.0f",
                                                    n, if (n > 1) "questions" else "question", r$effectif, r$noeud)),
                     div(class = "actions", retour, actionButton("reset", "Nouvel individu", class = "btn-primary"))))
    }
    info <- e$info
    champ <- if (info$type == "numerique") {
      tagList(textInput(e$champ, "Votre réponse", placeholder = "Nombre, jsp ou NA"),
              p(class = "muted", paste("Valeurs observées de", info$min, "à", info$max)))
    } else {
      selectInput(e$champ, "Votre réponse", c("Choisir…" = "", info$modalites), selectize = FALSE)
    }
    tagList(div(class = "etape", paste("Question", n + 1)),
            if (e$variable != e$principale)
              p(class = "decision", "Question suppléante pour", gsub("_", " ", e$principale)),
            h2(formuler_question(e$variable, info)), champ,
            div(class = "actions", retour, actionButton("suite", "Valider", class = "btn-primary")),
            actionLink("inconnu", "Je ne sais pas"))
  })
  ajouter <- function(e, valeur) {
    saisies <- reponses()
    saisies[[e$variable]] <- valeur
    reponses(saisies)
  }
  confirmation <- reactiveVal(NULL)
  observeEvent(input$suite, {
    e <- etat()
    req(!e$fini)
    valeur <- input[[e$champ]]
    if (e$info$type == "numerique" && length(valeur) == 1L && est_inconnu(valeur)) {
      ajouter(e, NA)
      return()
    }
    if (e$info$type == "numerique") {
      valeur <- suppressWarnings(as.numeric(sub(",", ".", trimws(valeur), fixed = TRUE)))
      if (length(valeur) != 1 || !is.finite(valeur)) {
        showNotification("Saisissez un nombre ou écrivez « jsp » si vous ne savez pas.", type = "error")
        return()
      }
      if (valeur < e$info$min || valeur > e$info$max) {
        confirmation(list(etape = e, valeur = valeur, modele = modele()))
        showModal(modalDialog(title = "Confirmer la valeur",
                              paste(valeur, "est hors de la plage observée."),
                              footer = tagList(modalButton("Corriger"), actionButton("confirmer", "Confirmer"))))
        return()
      }
    } else if (length(valeur) != 1 || !valeur %in% e$info$modalites) {
      showNotification("Choisissez une réponse.", type = "error")
      return()
    }
    ajouter(e, valeur)
  })
  observeEvent(input$confirmer, {
    attente <- req(confirmation())
    removeModal()
    confirmation(NULL)
    if (identical(modele(), attente$modele) && identical(etat(), attente$etape))
      ajouter(attente$etape, attente$valeur)
  })
  observeEvent(input$inconnu, {
    e <- etat()
    if (!e$fini) ajouter(e, NA)
  })
  observeEvent(input$retour, {
    saisies <- reponses()
    if (length(saisies)) reponses(head(saisies, -1))
  })
  observeEvent(input$reset, reponses(list()))
  output$historique <- renderUI({
    saisies <- reponses()
    req(length(saisies) > 0)
    m <- modele()
    e <- etat()
    id <- e$resultat$noeud
    trajet <- numeric()
    while (id > 1) {
      trajet <- c(id, trajet)
      id <- id %/% 2
    }
    deja_vues <- character()
    lignes <- list()
    for (enfant in trajet) {
      regle <- etat()$regles[[as.character(enfant)]]
      nom <- regle$variable
      valeur <- saisies[[nom]]
      test <- if (m$base$infos[[nom]]$type == "numerique") {
        paste(format(valeur, decimal.mark = ","), regle$condition)
      } else {
        paste("Réponse", valeur)
      }
      lignes[[length(lignes) + 1]] <- div(class = "ligne",
                                          if (!is.null(e$resultat$substitutions[[as.character(enfant %/% 2)]]))
                                            div(class = "muted", "Règle suppléante utilisée"),
                                          strong(gsub("_", " ", nom)), if (nom %in% deja_vues) " (réponse réutilisée)",
                                          div(test), div(class = "muted", sprintf("Nœud %.0f → %.0f · %s",
                                                                                  enfant %/% 2, enfant, regle$direction)))
      deja_vues <- c(deja_vues, nom)
    }
    inconnues <- names(saisies)[vapply(saisies, anyNA, logical(1))]
    tagList(hr(), h2("Pourquoi ce chemin ?"),
            if (length(inconnues)) p("Réponses inconnues", paste(gsub("_", " ", inconnues), collapse = ", ")),
            lignes,
            if (e$fini && e$variable != "<leaf>")
              div(class = "ligne", gsub("_", " ", e$variable), " · branche indéterminée"))
  })
  output$calcul <- renderUI({
    m <- modele()
    if (is.null(m$selection)) return(p("Pour voir l’arbre maximal et le calcul du CP, choisissez Règle du 1-SE puis cliquez sur Créer l’arbre."))
    details_1se(m$selection, m$classes, m$base$cible)
  })
  output$graphe <- renderUI({
    m <- modele()
    if (is.null(m)) return(p(class = "muted", "Le parcours apparaîtra ici après l’apprentissage."))
    id <- etat()$resultat$noeud
    decision <- if (id > 1) {
      regle <- etat()$regles[[as.character(id)]]
      variable <- regle$variable
      valeur <- reponses()[[variable]]
      condition <- if (is.numeric(valeur)) {
        paste(format(valeur, decimal.mark = ","), regle$condition)
      } else paste("=", valeur)
      div(class = "decision", paste(gsub("_", " ", variable), condition,
                                    "→", regle$direction, "· nœud", id))
    }
    tagList(div(class = "legende",
                tags$strong(paste("Cible ·", m$base$cible)),
                tags$span(class = "repere ici", paste("Nœud actuel", id)),
                tags$span(class = "repere bleu", "Chemin suivi")), decision,
            dessiner_arbre(m$arbre, id, m$classes, etat()$regles, m$base$cible),
            p(class = "aide", "N° identifie le nœud. « obs. » indique combien de dossiers y sont arrivés. Les feuilles indiquent la prédiction."))
  })
}
shinyApp(ui, server)
