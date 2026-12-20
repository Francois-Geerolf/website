# Classement thématique des jeux de données Insee (data/insee/index.qmd).
# Règles ordonnées : la première qui correspond l'emporte. On teste l'identifiant
# (dataset) puis l'intitulé (Title). Tout ce qui ne correspond à rien va dans
# « Autres ». Pour vérifier le classement :
#   Rscript -e 'source("data/insee/_insee_themes.R"); insee_themes_check()'

insee_theme_levels <- c(
  "Conjoncture",
  "Croissance et comptes nationaux",
  "Prix et inflation",
  "Emploi et chômage",
  "Salaires et coût du travail",
  "Revenus, niveau de vie et inégalités",
  "Consommation et épargne des ménages",
  "Logement, loyers et construction",
  "Entreprises, industrie et services",
  "Finances publiques",
  "Commerce extérieur et tourisme",
  "Population, santé et environnement",
  "Territoires",
  "Publications de l'Insee",
  "Nomenclatures et références",
  "Autres"
)

# Une ligne = c(thème, motif sur l'identifiant, motif sur l'intitulé).
# NA = pas de motif. Les motifs sont insensibles à la casse.
.insee_rules <- list(
  # --- Références d'abord (nomenclatures, listes) ---
  c("Nomenclatures et références",
    "^(A[0-9]{2,3}|A129|naf|table_NAF|nomenclature|Correspondance|definitions|dataset_list|idbank|liste-varietes|Varietes|ponderations|reference|matrice|COEFF|echantillon|resume|twitter|int_courts)",
    "nomenclature|intitulés courts|table de passage|liste des (vari|indic)|niveau de la nomenclature|pondération"),
  # --- Conjoncture ---
  c("Conjoncture",
    "^(ENQ-CONJ|CLIMAT|ICA-|ICA_|CONSO-MENAGES|conso-mensuelle|IPI-|IPI_|DEFAILLANCES|CREATIONS|DEMANDES|SUIVI|gscpi|PRINCIPAUX)",
    "conjoncture|climat des affaires|chiffre d'affaires|production industrielle|défaillances|créations d'entreprises|dépenses de consommation des ménages en biens"),
  # --- Logement (avant comptes nationaux : loyers) ---
  c("Logement, loyers et construction",
    "^(INDICES_LOYERS|SERIES_LOYERS|IRL|ILC|ILH|ILAT|ICC|CONSTRUCTION|PARC|irsoclog|LOG)",
    "loyer|logement|construction|bail commercial|parc de|habitation|immobili"),
  # --- Prix ---
  c("Prix et inflation",
    "^(IPC|IPCH|IPPI|IPPMP|IPEA|IPAGRI|IPPS|IPS-|IPGD|PPI|CPI|ICT|ICHT|IPLA|VOV|BT-|INDEX-BT|INDICE(?!-TRAITEMENT)|IND-)",
    "indice[s]? des prix|prix à la consommation|prix de production|prix des matières|prix moyens|inflation|prix à l'importation|index bâtiment|index BT|prix des logements"),
  # --- Emploi ---
  c("Emploi et chômage",
    "^(CHOMAGE|chomage|TAUX-CHOMAGE|EMPLOI|emploi|EMP|ESTEL|irsocess)",
    "chômage|emploi salarié|emploi intérieur|emploi total|taux d'emploi|demandeurs d'emploi|population active|taux d'activité|heures travaillées|effectifs"),
  # --- Salaires ---
  c("Salaires et coût du travail",
    "^(INDICE-TRAITEMENT|SALAIRES|salaires|SLS2010|SMIC|SMIC35|t_salaire|dads|irsocsdads|ICT-|ECMOSS|COUT-|REVALORISATION|WSBDM)",
    "salaire|smic|coût du travail|cotisations|rémunération"),
  # --- Finances publiques ---
  c("Finances publiques",
    "^(t_3|T_3|T_32|APU|DETTE|dette|COMPTES-ETAT|econ-fin-pub|CGD|CGO|GGD|GGO|CNA-[0-9]{4}-(DETTE|DEP)-APU|t_7301|T_7301|T_73|t_73|T_8215|ERI|Effort|engagements)",
    "administrations publiques|dette publique|déficit|prélèvements obligatoires|sécurité sociale|collectivités|administration centrale|maastricht|budget de l|impôts|fonction publique|recettes fiscales"),
  # --- Revenus ---
  c("Revenus, niveau de vie et inégalités",
    "^(reve-|DS_SRCV|RDB|RDBA|t_2101|t_2102|T_2101|T_2102|t_men|filosofi|irsoc|tranches|impact|FSI|cond)",
    "niveau de vie|revenu disponible|pouvoir d'achat|inégalit|pauvreté|patrimoine des ménages|redistribution|décile|revenus|privations"),
  # --- Consommation ---
  c("Consommation et épargne des ménages",
    "^(bdf[0-9]|conso-|CONSO|CNA-[0-9]{4}-CONSO|t_22|T_22|t_52|T_52|T_DEP_PRE|T_CONSO|t_2201|T_2201)",
    "consommation|épargne|dépense pré-engagée|biens durables"),
  # --- Commerce extérieur ---
  c("Commerce extérieur et tourisme",
    "^(TOURISME|BALANCE|t_zon|t_54|T_54|COMM|COM-|TRANSPORTS)",
    "exportations|importations|commerce extérieur|balance des paiements|tourisme|nuitées|fréquentation touristique"),
  # --- Population ---
  c("Population, santé et environnement",
    "^(ODD-|population|POPULATION|POP|DECES|NAISSANCES|naissance|MARIAGES|demo|referendum|presidentielles|rp[0-9])",
    "population|démograph|naissances|décès|mariages|espérance de vie|fécondité|ménages en France|élection|référendum|développement durable|santé|environnement|éducation"),
  # --- Territoires ---
  c("Territoires",
    "^(reference_IRIS|indic-stat|ZE|ze|arrond|canton|circo|depts|france2016|COM_|UEM|MET)",
    "IRIS|zone d'emploi|commune|département|région|canton|circonscription|territori|géographi"),
  # --- Entreprises ---
  c("Entreprises, industrie et services",
    "^(t_txmarge|t_coutprod|t_fbcfenf|t_manuf|t_serv|t_biens|T_71|t_71|T_7103|CNA-[0-9]{4}-(CPEB|FBCF)|ESANE|STES|NAG|entr|IC-)",
    "sociétés non financières|entreprises|industrie|branche|taux de marge|investissement|FBCF|production par|valeur ajoutée par branche|services marchands"),
  c("Publications de l'Insee",
    "^(insee_premiere|insee_focus|insee_analyses|insee_references|ip[0-9]|IP[0-9]|if[0-9]|IF[0-9]|ia[0-9]|IA[0-9]|if_|econ-gen|FPS|FPORSOC|ECRT|RPM|ENTFRA|TEES|TCRED|ir[0-9]|IR[0-9]|irsoc|ir_)",
    NA),
  # --- Comptes nationaux en dernier (ratisse large) ---
  c("Croissance et comptes nationaux",
    "^(t_|T_|T[0-9]|CNA|CNT|cna|TEE|tee|Tee|TES|Tes|gdp|quarterly|t_index|base)",
    "produit intérieur brut|PIB|comptes nationaux|tableau économique d'ensemble|entrées-sorties|secteurs institutionnels|comptes de patrimoine|comptes financiers|compte des")
)

insee_theme <- function(dataset, Title) {
  Title <- dplyr::coalesce(Title, "")
  out <- rep(NA_character_, length(dataset))
  for (r in .insee_rules) {
    hit <- is.na(out) & (
      (if (!is.na(r[2])) grepl(r[2], dataset, ignore.case = FALSE, perl = TRUE) else FALSE) |
      (if (!is.na(r[3])) grepl(r[3], Title, ignore.case = TRUE, perl = TRUE) else FALSE))
    out[hit] <- r[1]
  }
  factor(dplyr::coalesce(out, "Autres"), levels = insee_theme_levels)
}

insee_themes_check <- function(file = here::here("data", "_datasets.RData")) {
  load(file)
  d <- dplyr::filter(datasets, source == "insee")
  d$theme <- insee_theme(d$dataset, d$Title)
  print(table(d$theme))
  print(dplyr::filter(d, theme == "Autres")[, c("dataset", "Title")], n = 200)
  invisible(d)
}
