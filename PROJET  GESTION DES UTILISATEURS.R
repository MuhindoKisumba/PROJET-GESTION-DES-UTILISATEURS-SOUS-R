################################################################################
# PROJET : GESTION DES UTILISATEURS
# LANGAGE : R
# DESCRIPTION :
#   - Création d'une base de données en mémoire
#   - Ajout d'utilisateurs
#   - Modification
#   - Suppression
#   - Recherche
#   - Authentification
#   - Changement de mot de passe
#   - Activation / Désactivation
#   - Statistiques
#   - Export CSV
#   - Import CSV
################################################################################

options(stringsAsFactors = FALSE)

################################################################################
# BASE DE DONNEES
################################################################################

utilisateurs <- data.frame(
  id = integer(),
  nom = character(),
  prenom = character(),
  email = character(),
  telephone = character(),
  login = character(),
  motdepasse = character(),
  role = character(),
  actif = logical(),
  date_creation = character(),
  stringsAsFactors = FALSE
)

################################################################################
# FONCTION : GENERER ID
################################################################################

genererID <- function(){

    if(nrow(utilisateurs)==0){
        return(1)
    }

    max(utilisateurs$id)+1

}

################################################################################
# AJOUTER UTILISATEUR
################################################################################

ajouterUtilisateur <- function(nom,
                               prenom,
                               email,
                               telephone,
                               login,
                               motdepasse,
                               role){

    if(login %in% utilisateurs$login){

        cat("\nLogin déjà utilisé.\n")
        return(invisible())

    }

    if(email %in% utilisateurs$email){

        cat("\nAdresse email déjà utilisée.\n")
        return(invisible())

    }

    nouvelUtilisateur <- data.frame(

        id=genererID(),
        nom=nom,
        prenom=prenom,
        email=email,
        telephone=telephone,
        login=login,
        motdepasse=motdepasse,
        role=role,
        actif=TRUE,
        date_creation=as.character(Sys.Date()),
        stringsAsFactors = FALSE

    )

    assign("utilisateurs",
           rbind(utilisateurs,nouvelUtilisateur),
           envir=.GlobalEnv)

    cat("\nUtilisateur ajouté avec succès.\n")

}

################################################################################
# AFFICHER UTILISATEURS
################################################################################

afficherUtilisateurs <- function(){

    if(nrow(utilisateurs)==0){

        cat("\nAucun utilisateur enregistré.\n")
        return()

    }

    print(utilisateurs)

}

################################################################################
# RECHERCHER PAR LOGIN
################################################################################

rechercherUtilisateur <- function(login){

    resultat <- utilisateurs[utilisateurs$login==login,]

    if(nrow(resultat)==0){

        cat("\nUtilisateur introuvable.\n")
        return()

    }

    print(resultat)

}

################################################################################
# MODIFIER UTILISATEUR
################################################################################

modifierUtilisateur <- function(login,
                                nom=NULL,
                                prenom=NULL,
                                email=NULL,
                                telephone=NULL,
                                role=NULL){

    index <- which(utilisateurs$login==login)

    if(length(index)==0){

        cat("\nUtilisateur introuvable.\n")
        return()

    }

    if(!is.null(nom))
        utilisateurs$nom[index] <<- nom

    if(!is.null(prenom))
        utilisateurs$prenom[index] <<- prenom

    if(!is.null(email))
        utilisateurs$email[index] <<- email

    if(!is.null(telephone))
        utilisateurs$telephone[index] <<- telephone

    if(!is.null(role))
        utilisateurs$role[index] <<- role

    cat("\nModification effectuée.\n")

}

################################################################################
# SUPPRIMER
################################################################################

supprimerUtilisateur <- function(login){

    index <- which(utilisateurs$login==login)

    if(length(index)==0){

        cat("\nUtilisateur inexistant.\n")
        return()

    }

    assign("utilisateurs",
           utilisateurs[-index,],
           envir=.GlobalEnv)

    cat("\nUtilisateur supprimé.\n")

}

################################################################################
# AUTHENTIFICATION
################################################################################

connexion <- function(login,motdepasse){

    resultat <- utilisateurs[
        utilisateurs$login==login &
        utilisateurs$motdepasse==motdepasse &
        utilisateurs$actif==TRUE,
    ]

    if(nrow(resultat)==1){

        cat("\nConnexion réussie.\n")
        return(TRUE)

    }

    cat("\nIdentifiants incorrects.\n")
    FALSE

}

################################################################################
# CHANGER MOT DE PASSE
################################################################################

changerMotDePasse <- function(login,
                              ancien,
                              nouveau){

    index <- which(utilisateurs$login==login)

    if(length(index)==0){

        cat("\nUtilisateur introuvable.\n")
        return()

    }

    if(utilisateurs$motdepasse[index]!=ancien){

        cat("\nAncien mot de passe incorrect.\n")
        return()

    }

    utilisateurs$motdepasse[index] <<- nouveau

    cat("\nMot de passe modifié.\n")

}

################################################################################
# ACTIVER
################################################################################

activerUtilisateur <- function(login){

    index <- which(utilisateurs$login==login)

    if(length(index)==0){

        cat("\nUtilisateur introuvable.\n")
        return()

    }

    utilisateurs$actif[index] <<- TRUE

    cat("\nCompte activé.\n")

}

################################################################################
# DESACTIVER
################################################################################

desactiverUtilisateur <- function(login){

    index <- which(utilisateurs$login==login)

    if(length(index)==0){

        cat("\nUtilisateur introuvable.\n")
        return()

    }

    utilisateurs$actif[index] <<- FALSE

    cat("\nCompte désactivé.\n")

}

################################################################################
# STATISTIQUES
################################################################################

statistiques <- function(){

    cat("\n==============================\n")
    cat("STATISTIQUES\n")
    cat("==============================\n")

    cat("Nombre total :",nrow(utilisateurs),"\n")
    cat("Comptes actifs :",sum(utilisateurs$actif),"\n")
    cat("Comptes inactifs :",sum(!utilisateurs$actif),"\n")

    if(nrow(utilisateurs)>0){

        print(table(utilisateurs$role))

    }

}

################################################################################
# EXPORT CSV
################################################################################

exporterCSV <- function(fichier){

    write.csv(utilisateurs,
              fichier,
              row.names=FALSE)

    cat("\nExport terminé :",fichier,"\n")

}

################################################################################
# IMPORT CSV
################################################################################

importerCSV <- function(fichier){

    assign("utilisateurs",
           read.csv(fichier,
                    stringsAsFactors=FALSE),
           envir=.GlobalEnv)

    cat("\nImport terminé.\n")

}

################################################################################
# TRI
################################################################################

trierParNom <- function(){

    print(utilisateurs[order(utilisateurs$nom),])

}

################################################################################
# RECHERCHE PAR ROLE
################################################################################

rechercherRole <- function(role){

    print(utilisateurs[utilisateurs$role==role,])

}

################################################################################
# DONNEES D'ESSAI
################################################################################

ajouterUtilisateur(
    "KISUMBA",
    "Abdiel",
    "abdiel@gmail.com",
    "0999999999",
    "abdiel",
    "admin123",
    "Administrateur"
)

ajouterUtilisateur(
    "MUHINDO",
    "Patrick",
    "patrick@gmail.com",
    "0977777777",
    "patrick",
    "12345",
    "Utilisateur"
)

ajouterUtilisateur(
    "KAVIRA",
    "Aline",
    "aline@gmail.com",
    "0822222222",
    "aline",
    "motdepasse",
    "Manager"
)

ajouterUtilisateur(
    "MASIKA",
    "Grace",
    "grace@gmail.com",
    "0811111111",
    "grace",
    "grace2026",
    "Utilisateur"
)

################################################################################
# TESTS
################################################################################

afficherUtilisateurs()

rechercherUtilisateur("abdiel")

connexion("abdiel","admin123")

modifierUtilisateur(
    "abdiel",
    telephone="0812345678",
    role="Super Administrateur"
)

changerMotDePasse(
    "abdiel",
    "admin123",
    "NouveauPass2026"
)

desactiverUtilisateur("patrick")

activerUtilisateur("patrick")

statistiques()

trierParNom()

rechercherRole("Utilisateur")

exporterCSV("utilisateurs.csv")

