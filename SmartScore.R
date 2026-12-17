################################################################################
# 0) Charger les packages et définir les fonctions utilitaires
################################################################################

# install.packages("rpart")
library(rpart)
# install.packages("rpart.plot") # Optionnel : tracé de base R pris en relais si absent
library(rpart.plot)

# Fonction utilitaire pour les menus : accepte numéro, libellé exact, quitter (0), retour ou inconnu
demander_choix <- function(options, titre, autoriser_quitter = FALSE,
                           autoriser_retour = FALSE, autoriser_inconnu = FALSE) {
  cat("\n", titre, "\n", sep = "")
  for (i in seq_along(options)) {
    cat(sprintf("  %d: %s\n", i, options[i]))
  }
  if (autoriser_retour) {
    cat("  R: Retour à la question précédente\n")
  }
  if (autoriser_quitter) {
    cat("  0: Annuler / Quitter\n")
  }
  
  while (TRUE) {
    saisie <- trimws(readline(prompt = "Votre choix (numéro ou libellé) : "))
    
    if (autoriser_retour && tolower(saisie) %in% c("r", "retour")) {
      return("RETOUR")
    }
    
    if (autoriser_inconnu && est_inconnu(saisie)) {
      return("INCONNU")
    }
    
    if (autoriser_quitter && saisie == "0") {
      return(0)
    }
    
    if (grepl("^[0-9]+$", saisie)) {
      num <- suppressWarnings(as.integer(saisie))
      if (!is.na(num) && num >= 1 && num <= length(options)) {
        return(num)
      }
    }
    
    correspondance <- match(tolower(saisie), tolower(options))
    if (!is.na(correspondance)) {
      return(correspondance)
    }
    
    cat("Choix invalide. Tapez un numéro entre 1 et", length(options), "ou le texte exact.\n")
  }
}

# Générateur automatique de vraies questions (Sujet + Verbe + Complément)
formuler_question <- function(nom_var, info_var, libelles_perso = NULL) {
  if (!is.null(libelles_perso) && nom_var %in% names(libelles_perso)) {
    return(libelles_perso[[nom_var]])
  }
  
  nom_propre <- tolower(gsub("[_.]", " ", nom_var))
  
  if (info_var$type == "numerique") {
    return(sprintf("Quelle est la valeur mesurée pour : %s ?", nom_propre))
  } else if (info_var$type == "binaire" && all(tolower(info_var$modalites) %in% c("oui", "non", "yes", "no", "0", "1", "true", "false"))) {
    return(sprintf("L'individu présente-t-il la caractéristique suivante : %s ?", nom_propre))
  } else {
    return(sprintf("Quelle est la catégorie correspondant à : %s ?", nom_propre))
  }
}

# Détection souple des réponses inconnues ("NA", "na", "je ne sais pas", "jsp", etc.)
est_inconnu <- function(saisie) {
  s <- trimws(tolower(gsub("[[:punct:]]+", " ", saisie)))
  s <- gsub("\\s+", " ", s)
  s %in% c("na", "n a", "nsp", "jsp", "inconnu", "inconnue",
           "je ne sais pas", "je sais pas", "sais pas", "aucune idee", "aucune idée")
}

################################################################################
# 1) Fonction pour choisir et importer la base de données
################################################################################

importer_base <- function(source_donnees = NULL) {
  
  if (is.null(source_donnees)) {
    message("Veuillez sélectionner votre fichier de données (.csv)...")
    source_donnees <- file.choose()
  }
  
  if (is.character(source_donnees)) {
    if (!file.exists(source_donnees)) {
      stop(paste("Fichier introuvable :", source_donnees))
    }
    
    apercu <- readLines(source_donnees, n = 6, warn = FALSE)
    if (length(apercu) == 0L) stop("Le fichier sélectionné est vide.")
    
    separateur <- ifelse(grepl(";", apercu[1]), ";", ",")
    decimale <- ifelse(separateur == ";" && any(grepl("[0-9],[0-9]", apercu[-1])), ",", ".")
    
    df <- read.csv(
      file = source_donnees,
      sep = separateur,
      dec = decimale,
      fileEncoding = "UTF-8-BOM",
      stringsAsFactors = FALSE,
      na.strings = c("", "NA", "N/A", "null", "?")
    )
    
  } else if (is.data.frame(source_donnees)) {
    df <- as.data.frame(source_donnees)
    
  } else {
    stop("Format non reconnu : fournissez un chemin CSV, un data.frame, ou laissez vide.")
  }
  
  if (nrow(df) == 0L || ncol(df) == 0L) {
    stop("Le tableau importé est vide.")
  }
  
  return(df)
}

################################################################################
# 2) Fonction pour choisir la variable cible et auditer les variables
################################################################################

analyser_donnees <- function(df, nom_cible = NULL) {
  
  if (is.null(nom_cible)) {
    choix <- demander_choix(names(df), "Quelle est la variable cible à prédire ?", autoriser_quitter = TRUE)
    if (identical(choix, 0)) stop("Sélection annulée.")
    nom_cible <- names(df)[choix]
  }
  
  if (!nom_cible %in% names(df)) {
    stop(paste("La variable", nom_cible, "n'existe pas dans la base."))
  }
  
  cible_manquante <- is.na(df[[nom_cible]])
  cat("Lignes retirees car cible manquante :", sum(cible_manquante), "\n")
  df <- df[!cible_manquante, , drop = FALSE]
  if (nrow(df) < 2L) stop("Pas assez de lignes pour apprendre le modele.")
  df[[nom_cible]] <- droplevels(factor(df[[nom_cible]]))
  
  if (nlevels(df[[nom_cible]]) != 2L) {
    stop("Choisir une cible avec exactement deux classes.")
  }
  
  autres_colonnes <- setdiff(names(df), nom_cible)
  infos_colonnes <- list()
  
  for (col_nom in autres_colonnes) {
    colonne <- df[[col_nom]]
    
    if (all(is.na(colonne))) {
      warning(paste("Variable", col_nom, "ignorée (entièrement manquante)."))
      df[[col_nom]] <- NULL
      next
    }
    
    if (is.character(colonne) || is.factor(colonne) || is.logical(colonne)) {
      df[[col_nom]] <- droplevels(as.factor(colonne))
      modalites <- levels(df[[col_nom]])
      type_question <- ifelse(length(modalites) == 2L, "binaire", "choix_multiple")
      
      infos_colonnes[[col_nom]] <- list(
        type = type_question,
        modalites = modalites,
        nb_na = sum(is.na(colonne))
      )
      
    } else if (is.numeric(colonne)) {
      colonne[!is.finite(colonne)] <- NA
      df[[col_nom]] <- colonne
      if (all(is.na(colonne))) {
        warning(paste("Variable", col_nom, "ignorée (aucune valeur finie)."))
        df[[col_nom]] <- NULL
        next
      }
      infos_colonnes[[col_nom]] <- list(
        type = "numerique",
        min = min(colonne, na.rm = TRUE),
        max = max(colonne, na.rm = TRUE),
        nb_na = sum(is.na(colonne))
      )
    } else {
      warning(paste("Variable", col_nom, "ignorée (type non géré)."))
      df[[col_nom]] <- NULL
    }
  }
  
  if (length(infos_colonnes) == 0L) {
    stop("Aucun prédicteur utilisable n'a été conservé.")
  }
  
  cat("\n--- RÉSUMÉ DE LA BASE ---\n")
  cat("Nombre d'individus :", nrow(df), "\n")
  cat("Variable cible :", nom_cible, "(", paste(levels(df[[nom_cible]]), collapse = " / "), ")\n")
  cat("Répartition :", paste(names(table(df[[nom_cible]])), table(df[[nom_cible]]), sep = " = ", collapse = ", "), "\n")
  cat("Valeurs manquantes (toutes variables) :", sum(vapply(infos_colonnes, function(i) i$nb_na, integer(1))), "\n\n")
  
  return(list(
    donnees = df,
    cible = nom_cible,
    infos = infos_colonnes
  ))
}

################################################################################
# 3) Fonction pour créer l'arbre
################################################################################

entrainer_arbre <- function(base_prete,
                            methode = NULL,
                            max_questions = NULL,
                            seuil_purete = NULL,
                            afficher = TRUE) {
  
  df <- base_prete$donnees
  cible <- base_prete$cible
  formule <- as.formula(paste(cible, "~ ."))
  
  # Fonction interne de validation du seuil de pureté ]0.5 ; 1]
  valider_purete <- function(x) {
    length(x) == 1L && is.numeric(x) && is.finite(x) && x > 0.5 && x <= 1
  }
  
  if (is.null(methode)) {
    choix_m <- demander_choix(
      c("Arbre optimal (élagage automatique règle du 1-SE)",
        "En fonction du nombre maximum de questions",
        "En fonction de l'indice de pureté"),
      titre = "Quelle méthode souhaitez-vous utiliser pour construire l'arbre ?"
    )
    methode <- c("optimal", "nb_questions", "purete")[choix_m]
  }
  
  if (!methode %in% c("optimal", "nb_questions", "purete")) {
    stop("Méthode non reconnue : choisir 'optimal', 'nb_questions' ou 'purete'.")
  }
  
  # MÉTHODE 1 : ARBRE OPTIMAL (Élagage par la règle du 1-SE)
  if (methode == "optimal") {
    set.seed(123)
    arbre_complet <- rpart(formule, data = df, method = "class",
                           control = rpart.control(cp = 1e-11))
    
    table_cp <- arbre_complet$cptable
    ligne_min <- which.min(table_cp[, "xerror"])
    seuil_1se <- table_cp[ligne_min, "xerror"] + table_cp[ligne_min, "xstd"]
    ligne_1se <- which(table_cp[, "xerror"] <= seuil_1se)[1]
    
    arbre_final <- prune(arbre_complet, cp = table_cp[ligne_1se, "CP"])
  }
  
  # MÉTHODE 2 : EN FONCTION DU NOMBRE MAXIMUM DE QUESTIONS
  if (methode == "nb_questions") {
    if (!is.null(max_questions)) {
      if (length(max_questions) != 1L || !is.numeric(max_questions) || !is.finite(max_questions) ||
          max_questions < 1 || max_questions > 30 || max_questions != as.integer(max_questions)) {
        stop("max_questions doit être un entier compris entre 1 et 30.")
      }
      max_questions <- as.integer(max_questions)
    } else {
      while (TRUE) {
        saisie <- trimws(readline(prompt = "Combien de questions maximum souhaitez-vous (1 à 30, ex: 3) ? "))
        if (grepl("^[0-9]+$", saisie)) {
          val <- suppressWarnings(as.integer(saisie))
          if (!is.na(val) && val >= 1L && val <= 30L) {
            max_questions <- val
            break
          }
        }
        cat("Erreur : veuillez entrer un entier compris entre 1 et 30.\n")
      }
    }
    
    min_individus <- max(4L, as.integer(round(nrow(df) * 0.05)))
    controle <- rpart.control(
      maxdepth = max_questions,
      cp = 1e-11,
      minsplit = min_individus,
      minbucket = max(2L, floor(min_individus / 2))
    )
    
    arbre_final <- rpart(formule, data = df, method = "class", control = controle)
  }
  
  # MÉTHODE 3 : EN FONCTION DE L'INDICE DE PURETÉ
  if (methode == "purete") {
    if (!is.null(seuil_purete)) {
      if (!valider_purete(seuil_purete)) {
        stop("seuil_purete doit être un nombre strictement supérieur à 0.5 et inférieur ou égal à 1.")
      }
    } else {
      while (TRUE) {
        saisie <- trimws(readline(prompt = "Quel seuil de pureté visez-vous (entre 0.51 et 1, ex: 0.85) ? "))
        val <- suppressWarnings(as.numeric(gsub(",", ".", saisie)))
        if (valider_purete(val)) {
          seuil_purete <- val
          break
        }
        cat("Erreur : veuillez entrer un nombre décimal dans ]0.5 ; 1] (ex: 0.85).\n")
      }
    }
    
    min_individus <- max(4L, as.integer(round(nrow(df) * 0.05)))
    controle <- rpart.control(
      cp = 1e-11,
      minsplit = min_individus,
      minbucket = max(2L, floor(min_individus / 2))
    )
    arbre_brut <- rpart(formule, data = df, method = "class", control = controle)
    
    frame <- arbre_brut$frame
    nb_classes <- length(levels(df[[cible]]))
    probas_noeuds <- frame$yval2[, (nb_classes + 2):(2 * nb_classes + 1), drop = FALSE]
    purete_noeuds <- apply(probas_noeuds, 1, max)
    
    noeuds_ids <- as.numeric(rownames(frame))
    if (purete_noeuds[1] >= seuil_purete) {
      message("Attention : la classe majoritaire représente déjà ", round(100 * purete_noeuds[1], 1),
              "% de la base (>= seuil). Le seuil est appliqué à partir du 2e niveau de l'arbre.")
    }
    noeuds_purs <- noeuds_ids[purete_noeuds >= seuil_purete & frame$var != "<leaf>" & noeuds_ids != 1]
    
    if (length(noeuds_purs) > 0) {
      arbre_final <- snip.rpart(arbre_brut, toss = noeuds_purs)
    } else {
      arbre_final <- arbre_brut
    }
  }
  
  if (afficher) afficher_parcours(arbre_final, 1L)
  return(arbre_final)
}

################################################################################
# 4) Visualisation et déroulement du questionnaire individuel
################################################################################

afficher_parcours <- function(arbre, noeud_actuel) {
  numeros <- as.integer(rownames(arbre$frame))
  if (length(noeud_actuel) != 1L || !(noeud_actuel %in% numeros)) {
    stop("Le noeud demande est absent de l'arbre.")
  }
  
  chemin <- integer(0)
  n <- noeud_actuel
  while (n >= 1L) {
    chemin <- c(n, chemin)
    n <- n %/% 2L
  }
  
  couleurs <- rep("grey90", length(numeros))
  couleurs[numeros %in% chemin] <- "lightblue"
  couleurs[numeros == noeud_actuel] <- "orange"
  
  cat("\nPosition actuelle : noeud", noeud_actuel, "\n")
  
  tryCatch({
    if (requireNamespace("rpart.plot", quietly = TRUE)) {
      rpart.plot::rpart.plot(
        arbre,
        type = 2,
        extra = 104,
        nn = TRUE,
        box.col = couleurs,
        border.col = "grey40",
        fallen.leaves = TRUE,
        main = paste("Vous etes au noeud", noeud_actuel),
        sub = "Orange : ici | Bleu : chemin suivi | Gris : autres noeuds"
      )
    } else {
      plot(arbre, uniform = TRUE, margin = 0.1, main = paste("Vous etes au noeud", noeud_actuel))
      text(arbre, use.n = TRUE, all = TRUE, cex = 0.8)
    }
  }, error = function(e) {
    message("Graphique non affiche : ", conditionMessage(e),
            "\nAgrandir Plots puis relancer afficher_parcours() si besoin.")
  })
  
  invisible(chemin)
}

lancer_questionnaire <- function(mon_arbre,
                                 base_prete,
                                 individu_prerempli = NULL,
                                 libelles_questions = NULL,
                                 interactif = TRUE,
                                 afficher = interactif) {
  
  frame <- mon_arbre$frame
  splits <- mon_arbre$splits
  csplit <- mon_arbre$csplit
  
  if (interactif && nrow(frame) == 1L) {
    cat("\nArbre sans separation : resultat direct, aucune question.\n")
  }
  motif_arret <- "Feuille atteinte"
  
  noeuds_internes <- rownames(frame)[frame$var != "<leaf>"]
  index_splits <- numeric(length(noeuds_internes))
  names(index_splits) <- noeuds_internes
  
  pos <- 1
  for (i in seq_along(noeuds_internes)) {
    index_splits[i] <- pos
    n_idx <- which(rownames(frame) == noeuds_internes[i])
    pos <- pos + 1 + frame$ncompete[n_idx] + frame$nsurrogate[n_idx]
  }
  
  noeud_courant <- 1L
  reponses <- list()
  reponses_initiales <- list()
  historique <- list()
  
  if (!is.null(individu_prerempli)) {
    if (is.data.frame(individu_prerempli)) {
      individu_prerempli <- as.list(individu_prerempli[1, , drop = FALSE])
    }
    for (col in intersect(names(individu_prerempli), names(base_prete$infos))) {
      val_pre <- individu_prerempli[[col]][1]
      if (!is.na(val_pre)) {
        if (base_prete$infos[[col]]$type == "numerique") {
          valeur <- suppressWarnings(as.numeric(gsub(",", ".", as.character(val_pre))))
          valide <- length(valeur) == 1L && is.finite(valeur)
        } else {
          valeur <- as.character(val_pre)
          valide <- valeur %in% attr(mon_arbre, "xlevels")[[col]]
        }
        if (valide) {
          reponses[[col]] <- valeur
          reponses_initiales[[col]] <- valeur
        } else if (interactif) {
          warning(paste("Info préremplie ignorée pour", col, ": valeur invalide."))
        }
      }
    }
  }
  
  # Sous-fonction utilitaire pour poser une question clavier (principale ou suppléante)
  poser_question_clavier <- function(nom_v, info_v, num_q, badge, autoriser_ret) {
    texte_q <- formuler_question(nom_v, info_v, libelles_questions)
    cat(sprintf("\n[%s %d] %s\n", badge, num_q, texte_q))
    
    if (info_v$type == "numerique") {
      aide_retour <- ifelse(autoriser_ret, " | 'R' pour retour", "")
      cat(sprintf("(Valeurs observées : %.1f à %.1f | 'NA' ou 'je ne sais pas' si inconnu%s)\n",
                  info_v$min, info_v$max, aide_retour))
      while (TRUE) {
        saisie <- trimws(readline(prompt = "Votre réponse : "))
        if (autoriser_ret && tolower(saisie) %in% c("r", "retour")) {
          return(list(retour = TRUE, valeur = NULL))
        } else if (est_inconnu(saisie)) {
          return(list(retour = FALSE, valeur = NA))
        } else {
          val <- suppressWarnings(as.numeric(gsub(",", ".", saisie)))
          if (length(val) == 1L && is.finite(val)) {
            if (val < info_v$min || val > info_v$max) {
              conf <- tolower(trimws(readline(prompt = "Valeur hors de la plage observée. La confirmer ? (o/n) : ")))
              if (conf %in% c("o", "oui")) {
                return(list(retour = FALSE, valeur = val))
              }
            } else {
              return(list(retour = FALSE, valeur = val))
            }
          } else {
            cat("Erreur : entrez un nombre valide (ou 'NA' / 'je ne sais pas'",
                ifelse(autoriser_ret, " ou 'R'", ""), ").\n", sep = "")
          }
        }
      }
    } else {
      options_menu <- c(info_v$modalites, "Ne sait pas (NA)")
      choix <- demander_choix(options_menu,
                              titre = "Sélectionnez votre réponse :",
                              autoriser_retour = autoriser_ret,
                              autoriser_inconnu = TRUE)
      if (identical(choix, "RETOUR")) {
        return(list(retour = TRUE, valeur = NULL))
      } else if (identical(choix, "INCONNU") || choix == length(options_menu)) {
        return(list(retour = FALSE, valeur = NA))
      } else {
        return(list(retour = FALSE, valeur = info_v$modalites[choix]))
      }
    }
  }
  
  # Sous-fonction utilitaire pour évaluer la direction gauche/droite d'une règle de splits
  evaluer_direction_split <- function(idx_sp, nom_v, valeur_v) {
    info_v <- base_prete$infos[[nom_v]]
    if (info_v$type == "numerique") {
      seuil <- splits[idx_sp, "index"]
      direction <- splits[idx_sp, "ncat"]
      return(if (direction < 0) (valeur_v < seuil) else (valeur_v >= seuil))
    } else {
      modalites_modele <- attr(mon_arbre, "xlevels")[[nom_v]]
      pos_modalite <- match(as.character(valeur_v), modalites_modele)
      if (is.na(pos_modalite)) return(NA)
      id_ligne_csplit <- as.integer(splits[idx_sp, "index"])
      code_branche <- csplit[id_ligne_csplit, pos_modalite]
      if (is.na(code_branche) || !(code_branche %in% c(1, 3))) return(NA)
      return(code_branche == 1)
    }
  }
  
  if (interactif) {
    cat("\n========================================\n")
    cat("   DÉBUT DU QUESTIONNAIRE SMART-SCORE   \n")
    cat("========================================\n")
  }
  
  while (frame[as.character(noeud_courant), "var"] != "<leaf>") {
    
    if (afficher) afficher_parcours(mon_arbre, noeud_courant)
    
    nom_var <- as.character(frame[as.character(noeud_courant), "var"])
    info_var <- base_prete$infos[[nom_var]]
    ligne_split <- index_splits[as.character(noeud_courant)]
    
    indices_posees <- which(vapply(historique, function(h) isTRUE(h$posee_au_clavier), logical(1)))
    peut_revenir <- length(indices_posees) > 0
    # Nombre de questions réellement posées sur le parcours courant,
    # y compris les questions suppléantes (hors réponses préremplies).
    nb_deja_posees <- sum(vapply(historique, function(h) length(h$vars_effacer), integer(1)))
    vars_saisies_etape <- character(0)
    
    # 1. Acquisition de la réponse à la variable principale du nœud
    if (is.null(reponses[[nom_var]])) {
      if (!interactif) {
        reponses[[nom_var]] <- NA
        posee_clavier <- TRUE
      } else {
        num_question <- nb_deja_posees + 1L
        res_saisie <- poser_question_clavier(nom_var, info_var, num_question, "Question", peut_revenir)
        
        if (res_saisie$retour) {
          cible_retour <- tail(indices_posees, 1)
          for (idx in cible_retour:length(historique)) {
            if (isTRUE(historique[[idx]]$posee_au_clavier)) {
              for (v_eff in historique[[idx]]$vars_effacer) {
                reponses[[v_eff]] <- reponses_initiales[[v_eff]]
              }
            }
          }
          noeud_courant <- historique[[cible_retour]]$noeud
          historique <- if (cible_retour == 1) list() else historique[1:(cible_retour - 1)]
          cat("\n<< Retour à la question précédente...\n")
          next
        }
        
        reponses[[nom_var]] <- res_saisie$valeur
        vars_saisies_etape <- c(vars_saisies_etape, nom_var)
        posee_clavier <- TRUE
      }
    } else {
      if (interactif) {
        cat(sprintf("\n[Info déjà connue] %s = %s (question évitée)\n", nom_var, reponses[[nom_var]]))
      }
      posee_clavier <- FALSE
    }
    
    # 2. Si réponse principale inconnue (NA) : recherche d'un split suppléant (surrogate split)
    va_a_gauche <- NULL
    
    if (is.na(reponses[[nom_var]])) {
      n_comp <- frame[as.character(noeud_courant), "ncompete"]
      n_surr <- frame[as.character(noeud_courant), "nsurrogate"]
      suppleant_trouve <- FALSE
      
      if (n_surr > 0L) {
        debut_surr <- ligne_split + 1L + n_comp
        fin_surr <- ligne_split + n_comp + n_surr
        
        for (idx_s in debut_surr:fin_surr) {
          var_surr <- rownames(splits)[idx_s]
          if (!var_surr %in% names(base_prete$infos)) next
          info_surr <- base_prete$infos[[var_surr]]
          
          # Demander la variable suppléante si elle n'est pas déjà connue
          if (is.null(reponses[[var_surr]])) {
            if (!interactif) {
              reponses[[var_surr]] <- NA
              posee_surr <- TRUE
            } else {
              cat(sprintf("-> Réponse inconnue pour '%s' : recherche d'une variable suppléante...\n", nom_var))
              num_q_surr <- nb_deja_posees + length(vars_saisies_etape) + 1L
              res_surr <- poser_question_clavier(var_surr, info_surr, num_q_surr, "Question suppléante", FALSE)
              reponses[[var_surr]] <- res_surr$valeur
              vars_saisies_etape <- c(vars_saisies_etape, var_surr)
              posee_surr <- TRUE
            }
          } else {
            if (interactif) {
              cat(sprintf("\n[Suppléant déjà connu] %s = %s (question évitée)\n", var_surr, reponses[[var_surr]]))
            }
            posee_surr <- FALSE
          }
          
          # Si la variable suppléante est renseignée, tester l'orientation
          if (!is.na(reponses[[var_surr]])) {
            dir_surr <- evaluer_direction_split(idx_s, var_surr, reponses[[var_surr]])
            if (!is.na(dir_surr)) {
              va_a_gauche <- dir_surr
              suppleant_trouve <- TRUE
              historique[[length(historique) + 1]] <- list(
                noeud = noeud_courant,
                var = var_surr,
                vars_effacer = vars_saisies_etape,
                regle = paste0(nom_var, " = Inconnu -> [Suppléant] ", var_surr, " = ", reponses[[var_surr]]),
                posee_au_clavier = (posee_clavier || posee_surr)
              )
              break
            }
          }
        }
      }
      
      # Aucun suppléant exploitable : arrêt propre de la descente au nœud courant
      if (!suppleant_trouve) {
        if (interactif) {
          cat("Réponse inconnue (aucun suppléant exploitable) : arrêt de la descente et estimation au nœud actuel.\n")
        }
        motif_arret <- paste("Reponse inconnue pour", nom_var)
        historique[[length(historique) + 1]] <- list(
          noeud = noeud_courant,
          var = nom_var,
          vars_effacer = vars_saisies_etape,
          regle = paste(nom_var, "= Inconnu"),
          posee_au_clavier = posee_clavier
        )
        break
      }
      
    } else {
      # 3. Réponse principale connue : enregistrement et calcul de la branche suivante
      dir_princ <- evaluer_direction_split(ligne_split, nom_var, reponses[[nom_var]])
      if (is.na(dir_princ)) {
        motif_arret <- paste("Modalite absente ou inconnue au noeud pour", nom_var)
        if (interactif) cat(motif_arret, "- estimation au noeud actuel.\n")
        break
      }
      
      va_a_gauche <- dir_princ
      historique[[length(historique) + 1]] <- list(
        noeud = noeud_courant,
        var = nom_var,
        vars_effacer = vars_saisies_etape,
        regle = paste(nom_var, "=", reponses[[nom_var]]),
        posee_au_clavier = posee_clavier
      )
    }
    
    noeud_courant <- if (va_a_gauche) (2L * noeud_courant) else (2L * noeud_courant + 1L)
  }
  
  # 4. Affichage et restitution des résultats finaux au nœud atteint
  if (afficher) afficher_parcours(mon_arbre, noeud_courant)
  
  ligne_finale <- frame[as.character(noeud_courant), ]
  effectif <- ligne_finale$n
  nb_classes <- length(levels(base_prete$donnees[[base_prete$cible]]))
  
  probas_vec <- as.numeric(ligne_finale$yval2[(nb_classes + 2):(2 * nb_classes + 1)])
  names(probas_vec) <- levels(base_prete$donnees[[base_prete$cible]])
  classe_predite <- names(which.max(probas_vec))
  score_pred <- as.numeric(max(probas_vec))
  
  effectifs_classes <- as.numeric(ligne_finale$yval2[2:(nb_classes + 1)])
  names(effectifs_classes) <- names(probas_vec)
  
  if (interactif) {
    nb_questions_posees <- sum(vapply(historique, function(h) length(h$vars_effacer), integer(1)))
  } else {
    vars_rencontrees <- vapply(historique, function(h) h$var, character(1))
    nb_questions_posees <- length(unique(vars_rencontrees))
  }
  chemin_regles <- vapply(historique, function(h) h$regle, character(1))
  
  if (interactif) {
    cat("\n========================================\n")
    cat("           RÉSULTAT DU SCORING          \n")
    cat("========================================\n")
    cat("Questions posées :", nb_questions_posees, "sur", length(base_prete$infos), "variables\n")
    cat("Chemin parcouru  :", paste(chemin_regles, collapse = " -> "), "\n")
    cat("Classe prédite   :", classe_predite, "\n")
    cat("Scores (probas)  :\n")
    print(round(probas_vec * 100, 1))
    cat("Motif arret     :", motif_arret, "\n")
    cat("Effectif apprentissage au noeud :", effectif, "\n")
    cat("Effectifs par classe :\n")
    print(effectifs_classes)
    cat("========================================\n")
  }
  
  return(list(
    classe = classe_predite,
    probabilites = probas_vec,
    score = score_pred,
    effectif = effectif,
    effectifs_classes = effectifs_classes,
    noeud = noeud_courant,
    motif_arret = motif_arret,
    nb_questions = nb_questions_posees,
    reponses = reponses,
    chemin = chemin_regles
  ))
}

################################################################################
# 5) Évaluation du questionnaire
################################################################################

evaluer_arbre <- function(mon_arbre, donnees, base_prete, classe_positive) {
  cible <- base_prete$cible
  niveaux <- levels(base_prete$donnees[[cible]])
  if (!classe_positive %in% niveaux) {
    stop(paste("classe_positive doit être l'un des niveaux :", paste(niveaux, collapse = ", ")))
  }
  classe_negative <- setdiff(niveaux, classe_positive)[1]
  
  n <- nrow(donnees)
  preds <- character(n)
  nb_q <- numeric(n)
  
  for (i in seq_len(n)) {
    res_i <- lancer_questionnaire(
      mon_arbre = mon_arbre,
      base_prete = base_prete,
      individu_prerempli = donnees[i, , drop = FALSE],
      interactif = FALSE,
      afficher = FALSE
    )
    preds[i] <- res_i$classe
    nb_q[i] <- res_i$nb_questions
  }
  
  obs_fac <- factor(donnees[[cible]], levels = niveaux)
  pred_fac <- factor(preds, levels = niveaux)
  mat <- table(Observe = obs_fac, Predit = pred_fac)
  
  vp <- mat[classe_positive, classe_positive]
  fn <- mat[classe_positive, classe_negative]
  vn <- mat[classe_negative, classe_negative]
  fp <- mat[classe_negative, classe_positive]
  
  sens <- if ((vp + fn) > 0) vp / (vp + fn) else NA_real_
  spec <- if ((vn + fp) > 0) vn / (vn + fp) else NA_real_
  
  return(list(
    matrice = mat,
    nb_feuilles = sum(mon_arbre$frame$var == "<leaf>"),
    accuracy = mean(obs_fac == pred_fac),
    sensibilite = sens,
    specificite = spec,
    nb_moyen_questions = mean(nb_q)
  ))
}

comparer_methodes <- function(base_prete,
                              prop_test = 0.3,
                              max_questions = c(2, 3),
                              seuil_purete = NULL,
                              graine = 42,
                              classe_positive = NULL) {
  
  if (length(prop_test) != 1L || !is.numeric(prop_test) || prop_test <= 0 || prop_test >= 1) {
    stop("prop_test doit être strictement compris entre 0 et 1.")
  }
  
  df <- base_prete$donnees
  cible <- base_prete$cible
  niveaux <- levels(df[[cible]])
  
  if (is.null(classe_positive)) {
    classe_positive <- niveaux[2]
  } else if (!classe_positive %in% niveaux) {
    stop(paste("classe_positive invalide. Choisir parmi :", paste(niveaux, collapse = ", ")))
  }
  classe_negative <- setdiff(niveaux, classe_positive)[1]
  
  # Découpage stratifié par classe (au moins 2 observations par classe requises)
  set.seed(graine)
  idx_test <- integer(0)
  for (niv in niveaux) {
    idx_niv <- which(df[[cible]] == niv)
    if (length(idx_niv) < 2L) {
      stop("Chaque classe doit contenir au moins 2 observations avant le découpage.")
    }
    n_test_niv <- max(1L, min(length(idx_niv) - 1L, as.integer(round(prop_test * length(idx_niv)))))
    idx_test <- c(idx_test, sample(idx_niv, n_test_niv))
  }
  
  base_app <- base_prete
  base_app$donnees <- df[-idx_test, , drop = FALSE]
  test <- df[idx_test, , drop = FALSE]
  
  lignes <- list()
  matrices <- list()
  
  # Référence : classe majoritaire
  majoritaire <- names(which.max(table(base_app$donnees[[cible]])))
  obs_fac <- factor(test[[cible]], levels = niveaux)
  pred_maj <- factor(rep(majoritaire, nrow(test)), levels = niveaux)
  mat_maj <- table(Observe = obs_fac, Predit = pred_maj)
  vp <- mat_maj[classe_positive, classe_positive]
  fn <- mat_maj[classe_positive, classe_negative]
  vn <- mat_maj[classe_negative, classe_negative]
  fp <- mat_maj[classe_negative, classe_positive]
  
  lignes[[1]] <- data.frame(
    methode = "Classe majoritaire",
    nb_feuilles = 1L,
    accuracy_test = round(mean(obs_fac == pred_maj), 4),
    sensibilite = round(vp / (vp + fn), 4),
    specificite = round(vn / (vn + fp), 4),
    nb_moyen_questions = 0,
    stringsAsFactors = FALSE
  )
  matrices[["Classe majoritaire"]] <- mat_maj
  
  ajouter <- function(nom, arbre) {
    e <- evaluer_arbre(arbre, test, base_app, classe_positive)
    lignes[[length(lignes) + 1]] <<- data.frame(
      methode = nom,
      nb_feuilles = e$nb_feuilles,
      accuracy_test = round(e$accuracy, 4),
      sensibilite = round(e$sensibilite, 4),
      specificite = round(e$specificite, 4),
      nb_moyen_questions = round(e$nb_moyen_questions, 2),
      stringsAsFactors = FALSE
    )
    matrices[[nom]] <<- e$matrice
  }
  
  ajouter("Optimal (1-SE)", entrainer_arbre(base_app, methode = "optimal", afficher = FALSE))
  for (q in max_questions) {
    ajouter(paste("Max", q, "questions"),
            entrainer_arbre(base_app, methode = "nb_questions", max_questions = q, afficher = FALSE))
  }
  if (!is.null(seuil_purete)) {
    ajouter(paste0("Pureté ", round(100 * seuil_purete), "%"),
            entrainer_arbre(base_app, methode = "purete", seuil_purete = seuil_purete, afficher = FALSE))
  }
  
  tab <- do.call(rbind, lignes)
  attr(tab, "matrices_confusion") <- matrices
  attr(tab, "classe_positive") <- classe_positive
  
  cat("\nComparaison stratifiée sur", nrow(test), "individus de test (classe positive :", classe_positive, ")\n")
  print(tab, row.names = FALSE)
  return(invisible(tab))
}

################################################################################
# 6) Fonction finale clé en main : smart_score()
################################################################################

smart_score <- function(source_donnees = NULL,
                        nom_cible = NULL,
                        methode = NULL,
                        max_questions = NULL,
                        seuil_purete = NULL,
                        individu_prerempli = NULL,
                        libelles_questions = NULL,
                        interactif = interactive(),
                        afficher = interactif) {
  
  if (!interactif) {
    if (is.null(source_donnees) || is.null(nom_cible)) {
      stop("En mode non interactif (interactif = FALSE), fournir source_donnees et nom_cible.")
    }
    if (is.null(methode)) methode <- "optimal"
  }
  
  df <- importer_base(source_donnees)
  base_prete <- analyser_donnees(df, nom_cible = nom_cible)
  
  mon_arbre <- entrainer_arbre(
    base_prete = base_prete,
    methode = methode,
    max_questions = max_questions,
    seuil_purete = seuil_purete,
    afficher = afficher
  )
  
  evaluations <- list()
  continuer <- TRUE
  
  while (continuer) {
    res <- lancer_questionnaire(
      mon_arbre = mon_arbre,
      base_prete = base_prete,
      individu_prerempli = individu_prerempli,
      libelles_questions = libelles_questions,
      interactif = interactif,
      afficher = afficher
    )
    evaluations[[length(evaluations) + 1]] <- res
    
    individu_prerempli <- NULL
    
    if (!interactif) {
      continuer <- FALSE
    } else {
      choix_suite <- demander_choix(
        c("Oui", "Non"),
        titre = "Souhaitez-vous interroger un autre individu avec ce modèle ?"
      )
      if (choix_suite != 1) continuer <- FALSE
    }
  }
  
  return(invisible(list(
    donnees = base_prete$donnees,
    cible = base_prete$cible,
    arbre = mon_arbre,
    evaluations = evaluations
  )))
}

################################################################################
# Exemples d'utilisation (décommenter pour tester)
################################################################################

# # 1) Choisir le fichier de la base d'apprentissage
# df <- importer_base()
# 
# # 2) Choisir la variable cible dans le menu
# base_prete <- analyser_donnees(df)
# 
# # 3) Comparer les methodes sur un echantillon mis de cote
# tableau <- comparer_methodes(base_prete)
# 
# # 4) Lancer le questionnaire interactif
# resultat <- smart_score(
#   source_donnees = base_prete$donnees,
#   nom_cible = base_prete$cible
# )