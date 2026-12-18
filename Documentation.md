# Documentation

Ce document decrit l'organisation actuelle du bac a sable
`lsnmacrofootprint`. Le depot contient des scripts R modifiables librement par
des statisticiens; il n'est pas structure comme un package R formel.

## Demarrage

Depuis la racine du projet:

Sur un nouveau poste, regler `install_missing_packages <- TRUE` dans
`config/config.R` avant le chargement pour installer les dependances manquantes.

```r
source("scripts/setup.R", encoding = "UTF-8")
```

`scripts/setup.R`:

1. lit `config/config.R`;
2. verifie les packages R necessaires;
3. installe les packages manquants si `install_missing_packages <- TRUE`;
4. verifie l'environnement Python de Timestral si `do_use_timestral <- TRUE`, et
   l'installe selon la meme regle;
5. charge les packages;
6. source les fonctions du projet.

`scripts/setup.R` regroupe le registre des dependances, leur verification et
les fonctions d'installation.
Les packages CRAN incluent `readsdmx`, `Rilostat` et `rvest`. Avec
`do_clean_outliers <- TRUE`, `fbi` est requis et installe depuis
[`cykbennie/fbi`](https://github.com/cykbennie/fbi) via `remotes`, ajoute si
necessaire. Avec `FALSE`, `fbi` n'est ni installe ni exige. Le setup attache les
packages CRAN; les appels a `fbi` utilisent explicitement son namespace.
Avec `do_use_timestral <- TRUE`, le package `reticulate` et l'environnement
Python decrit dans [Timestral](#timestral) sont aussi requis. Avec `FALSE`, ils
ne sont ni installes ni exiges.

Regler `config/config.R` avant de charger le setup, qui relit ce fichier.
Une affectation dans la console avant le setup ne remplace donc pas la
configuration. Le setup installe les dependances manquantes seulement si
`install_missing_packages <- TRUE`; avec `FALSE`, il les signale sans installation.
L'installation verifie ensuite que tous les packages selectionnes sont charges
par `requireNamespace()` et signale ceux qui restent manquants.

`DESCRIPTION` contient les metadonnees d'un projet de scripts (`Type: Project`).
Le depot ne se charge pas avec `library(lsnmacrofootprint)` et ne propose pas
de commande de construction ou d'installation de package.

Preparer les fichiers publics decrits dans [Donnees FIGARO](#donnees-figaro),
puis lancer le pipeline principal:

```r
source("scripts/main.R")
```

`scripts/main.R` construit les comptes directs, puis les footprints.

## Configuration

Les parametres modifiables sont centralises dans `config/config.R`.

| Parametre | Description |
| --- | --- |
| `download_dir` | Dossier de cache et telechargement local. |
| `output_dir` | Dossier des CSV produits par les builders. |
| `figaro_data_dir` | Dossier FIGARO cree par le lancement; plusieurs lecteurs utilisent encore le chemin fixe `data_figaro`. |
| `default_years` | Plage de reference; les builders conservent leurs propres annees par defaut. |
| `default_indics` | Indicateurs traites par defaut. |
| `default_tgt_indics` | Indicateurs pour lesquels une cible est construite. |
| `provisional_years` | Annees observees publiees comme provisoires (flag `p`; defaut `2025`), voir [Comptes observes](#comptes-observes). |
| `install_missing_packages` | Si `TRUE`, installe les packages R manquants. |
| `write_output` | Ecrit les CSV de resultats locaux (defaut: `TRUE`), sans export en base. |
| `do_clean_outliers` | Active le nettoyage des outliers dans les tendances. |
| `do_use_timestral` | Ajoute le modele Timestral-5M aux tendances (defaut: `TRUE`), voir [Timestral](#timestral). |
| `timestral_dir` | Dossier de l'environnement Python de Timestral (defaut: `timestral`, a la racine du projet). |
| `random_seed` | Graine des simulations Monte Carlo des tendances, appliquee au debut de chaque indicateur (`NULL` : pas de graine). |
| `verbose` | Active les logs de progression. |

## Arborescence

| Dossier | Contenu |
| --- | --- |
| `config/` | Configuration locale non sensible. |
| `scripts/` | Setup, main pipeline et orchestration. |
| `obs_accounts/` | Builders des comptes observes. |
| `trd_accounts/` | Construction des comptes tendanciels. |
| `tgt_accounts/` | Construction des trajectoires cibles. |
| `footprints/` | Calcul des empreintes macro-economiques. |
| `db/` | Connexion a la base de donnees et exports. |
| `utils/` | Fonctions communes. |
| `metadata/` | Nomenclatures et tables de correspondance. |
| `disaggregation/` | Travaux EEIO et desagregation. |
| `data_figaro/` | Donnees FIGARO locales au format Parquet. |
| `data_raw/` | Sources brutes telechargees (dont les taux de change OCDE). |
| `data_temp/` | Cache local, dont l'inverse de Leontief. |
| `data_output/` | Fichiers CSV produits. |
| `timestral/` | Environnement Python de Timestral, cree par `install_timestral()` et exclu de Git. |

Tous les chemins sourcees dans les scripts sont en minuscules.

## Comptes observes

Les fonctions de comptes observes suivent le format:

```text
build_<indic>_obs_accounts()
```

Exemples:

```r
build_art_obs_accounts()
build_geq_obs_accounts()
build_ghg_obs_accounts()
```

Les 12 indicateurs observes sont:

```r
c("ART", "ECO", "GEQ", "GHG", "HAZ", "IDR",
  "KNW", "MAT", "NRG", "SOC", "WAS", "WAT")
```

Les sorties sont ecrites dans `data_output` sous la forme:

```text
accounts_obs_<indic>.csv
```

Colonnes attendues:

| Colonne | Description |
| --- | --- |
| `serie_id` | Identifiant de serie, par exemple `geq_obs`. |
| `country` | Code pays FIGARO. |
| `industry` | Branche FIGARO. |
| `year` | Annee. |
| `value` | Valeur de l'indicateur. |
| `unit` | Unite de la valeur. |
| `flag` | Origine ou qualite de la valeur. |
| `lastupdate` | Date de production. |

Annees provisoires : `provisional_years` (`config/config.R`, 2025 par defaut)
liste les annees observees publiees comme provisoires, signalees `p` dans les
comptes et les empreintes. Pour ces annees, les impacts sont modelises en
l'absence de donnees publiees, ou les donnees FIGARO definitives ne sont pas
encore disponibles. Les valeurs peuvent donc etre revisees aux mises a jour
suivantes.

Les builders disposent d'un argument `verbose` pour afficher les grandes etapes:
chargement des metadata, chargement FIGARO, construction des comptes et donnees
finales.

### Sources et controles des douze indicateurs

Tous les producteurs observes et les controles `check_*_obs_accounts_output_data()` partagent
les chargeurs des fichiers `obs_accounts/<indic>/<indic>_accounts_sources.R`.
Chaque controle couvre toutes les entrees lues par son builder, y compris les
fichiers FIGARO annuels (agregats, et consommations intermediaires pour HAZ et
WAT), avec les memes filtres, correspondances et regles de priorite entre
sources.
Les caches Eurostat ecrits par ces chargeurs utilisent `TIME_PERIOD` et
`OBS_VALUE`. Les anciens caches `time`/`values` sont convertis en memoire a la
lecture, sans etre reecrits. Les autres formats sont conserves selon la source:
Parquet, CSV large UNEP, CSV ILOSTAT, observations PRODCOM mixtes et fichiers BTS
delimites par des points-virgules.

| Indicateur | Sources partagees |
| --- | --- |
| ART | Stock SIRENE et historique des etablissements (Parquet). |
| ECO | Agregats annuels FIGARO (Parquet). |
| GEQ | Remunerations horaires ILOSTAT par sexe et secteur. |
| GHG | Eurostat, extension EDGAR/AEA et OCDE. |
| HAZ | Productions totale (`ds-059359`) et vendue (`ds-059358`) PRODCOM, total UE officiel Eurostat `env_chmhaz`, production d'engrais FAOSTAT. |
| IDR | Fichiers BTS de l'Insee, rapports interdeciles des salaires OCDE (`DSD_EARNINGS@DEC_I`), parts de remuneration ILOSTAT par decile (repli hors OCDE). |
| KNW | Depenses ANBERD, frais de personnel de R&D Eurostat, couts de formation Eurostat CVT et agregats OCDE STAN. |
| MAT | Extraction domestique Eurostat `env_ac_mfa` (pays europeens) et UNEP (export detaille `mfa13`), par categorie et sous-categorie de biomasse ; une source par serie pays x categorie. |
| NRG | Comptes Eurostat (series ecartees : `nrg_excluded_eurostat_series()`), comptes ONS (Royaume-Uni) et Statistique Canada, donnees JRC 2015, comptes GES et production electrique Ember pour les autres pays. |
| SOC | Masses salariales URSSAF (champ ESS), production non marchande Eurostat (`naio_10_cp15`), stock SIRENE des unites legales. |
| WAS | Production de dechets Eurostat et OCDE (une source par serie, Russie OCDE ecartee) ; extraction UNEP pour les industries extractives. |
| WAT | Prelevements d'eau OCDE ; AQUASTAT (Banque mondiale) et production thermique Ember pour les pays absents de l'OCDE. |

Les controles lisent uniquement les caches locaux par defaut
(`use_temp_data = TRUE`, `refresh_sources = FALSE`). Un cache absent ou invalide
est signale dans `source_errors`; sa couverture vaut zero. Aucun telechargement
ni calcul d'extension EDGAR n'est lance dans ce mode.

```r
nrg_check <- check_nrg_obs_accounts_output_data(years = 2014:2023)
was_check <- check_was_obs_accounts_output_data(years = seq(2010, 2022, 2))
ghg_check <- check_ghg_obs_accounts_output_data(years = 2010:2024)
knw_check <- check_knw_obs_accounts_output_data(years = 2010:2024)
soc_check <- check_soc_obs_accounts_output_data(years = 2020:2023)

# Rafraichissement explicite des sources pour la plage demandee.
nrg_check <- check_nrg_obs_accounts_output_data(
  years = 2014:2023, refresh_sources = TRUE
)
```

L'ancien appel `use_temp_data = FALSE` demande egalement un rafraichissement.
Les nouveaux fichiers sont controles avant de remplacer le cache existant;
si le telechargement ou la validation echoue, l'erreur figure dans `source_errors`
et l'ancien cache reste disponible pour un prochain appel. Un rafraichissement peut remplacer
la plage d'annees presente dans le cache par celle demandee.

Ces rapports mesurent la disponibilite des donnees chargees avant imputation.
Les sources reparties par NVA sont controlees avant cette repartition: le rapport
ne valide pas ses poids. Les couts CVT de KNW reprennent la selection des
annees les plus proches appliquee par leur builder. Le rapport peut donc
montrer une couverture pour une annee utilisant des donnees d'une autre annee.
Les chargeurs ILOSTAT de GEQ et IDR ne retiennent que les annees observees ; les
annees manquantes d'un pays sont completees par `complete_series()`.
Les conversions monetaires ANBERD sont appliquees apres chargement par le builder;
le controle verifie la presence d'un taux pour chaque zone ANBERD et chaque annee,
sans telechargement hors rafraichissement explicite. ANBERD est charge en monnaie
nationale (`XDC`, cache `DSD_ANBERD_XDC.csv`) puis converti en euros au taux de
change de marche de chaque pays (`OECD_ANBERD_CURRENCIES.csv`), comme les
agregats FIGARO; les montants en USD PPA ne sont plus utilises.
Le volet R&D de KNW ne retient que les frais de personnel : la part des frais de
personnel dans la R&D des entreprises (Eurostat `rd_e_berdcostr2`, cache
`rd_e_berdcostr2.csv`) est interpolee entre les annees publiees, puis prise
pour l'activite la plus fine disponible (`eurostat_berd_correspondence_table_nace_r2.csv`),
la section ou le total national. A defaut, la mediane annuelle des pays
renseignes est utilisee et la valeur est signalee `e`.
Les taux de change OCDE (`utils/utils_monetary_conversion.R`) sont des sources
brutes stockees dans `data_raw/OECD_<devise>.csv` et lues via
`read_accounts_source_cache()` : `use_temp_data = FALSE` force le telechargement,
`allow_download = FALSE` interdit tout acces reseau. Un taux absent ou un echec de
telechargement arrete le calcul (aucun ancien cache ni parite fixe de secours).

`status = "OK"` signifie qu'au moins une unite source exploitable est presente;
les pourcentages donnent la couverture. Dans la synthese, une annee n'est `OK`
que si chacune des entrees requises par le builder l'est aussi (fichiers FIGARO
compris). Les conditions qui arretent un builder sont controlees :
- IDR : fichiers BTS de chaque annee et au moins un D9/D1 francais OCDE
  (rapport `blocking` sinon) ; ILOSTAT n'est pas bloquant ;
- SOC : masse salariale URSSAF pour chaque branche francaise a NVA positive
  (rapport `urssaf_fr_complete`), part non marchande Eurostat
  (`eurostat_nonmarket`) et effectifs SIRENE (`sirene`) ;
- KNW : taux de change par zone et par annee (`exchange_rates`), part BERD des
  frais de personnel lisible ;
- NRG : sources JRC, ONS et Statistique Canada lisibles, comptes GES et donnees
  Ember presents pour chaque annee.
GEQ controle les trois valeurs de remuneration par secteur. Pour KNW, la synthese
mesure la disponibilite conjointe ANBERD x BERD (`research`) et CVT x STAN sur les
memes cles `(year, country, industry)` (`training_stan`). Pour WAT, une cellule
n'est couverte que si le pays-annee dispose de prelevements de distribution
(section E OCDE ou usages municipaux AQUASTAT). Pour ART et SOC, la couverture
etrangere reste structurellement complete puisque leurs comptes sont fixes a zero
hors France.

Les chargeurs et les controles sont charges par `scripts/setup.R` pour les douze
indicateurs. Les calculs de repartition, de trajectoire et d'imputation restent
dans les builders et leurs utilitaires.

Pour GHG, la synthese retient Eurostat, puis l'extension, puis l'OCDE pour chaque
cle `(year, country, industry)`. Le rapport inclut `estimated` pour la couverture
de l'extension et `selected_sources` pour les lignes effectivement retenues.
L'extension couvre les annees demandees comprises entre la derniere annee
d'`env_ac_ghgfp` + 1 et l'annee precedant l'annee courante ; elle est vide si
Eurostat est a jour. Elle prolonge les series Eurostat par l'evolution d'une
estimation EDGAR (`estimate_ghg_from_edgar(official_aea = FALSE)`, meme methode
pour tous les pays, cache `estimated_ghg_edgar_<annees>.csv`) : valeur = Eurostat
(derniere annee) x estimation (annee) / estimation (derniere annee Eurostat), par
pays et branche (evolution du pays si celle de la branche est incalculable). Pour
les pays de l'UE, les evolutions par branche sont recalees pour que le total du
pays suive l'evolution des emissions trimestrielles Eurostat (`env_ac_aigg_q`,
total branches et menages, cache `env_ac_aigg_q.csv`). Les pays sans serie
Eurostat (ME) ne sont pas estimes. Les valeurs de l'extension sont signalees `e`,
sauf sur les annees provisoires (`provisional_years`, voir plus haut) ou `p`
remplace tout autre flag.
EDGAR : version `EDGAR_2026_GHG` ; une annee absente d'un fichier (gaz
fluores 2025) reprend la derniere annee disponible. Les donnees OCDE de transport
aerien et maritime non encore publiees sont reconduites depuis la derniere annee
(aerien : x evolution mondiale de l'aviation EDGAR). L'agregat EDGAR
Serbie-Montenegro (`SCG`) est reparti entre RS et ME au prorata de leur
production FIGARO, et les totaux CO2e sont planchers a zero. Un test sur 2023-2024
(Eurostat 2023 prolonge, compare a Eurostat 2024) donne un ecart au total pays de
moins de 1 % hors Europe ; pour l'UE, 0,6 % avec le recalage trimestriel (2,2 %
avec l'evolution EDGAR seule, 3,2 a 3,4 % pour une reconduction ou une tendance).
Le builder GHG observe couvre 2010-2025. Le chargeur OCDE
reutilise le cache de production `oecd_aea_<debut>_<fin>.csv`, y compris pour un
controle portant sur une partie de sa periode, ou l'ancien `DSD_AEA_GHG.csv`.

Pour NRG, l'indicateur est le total R30 des comptes de flux d'energie (pertes de
transformation et chaleur dissipee, hors energie utilisee comme matiere premiere).
Les pays absents d'Eurostat sont traites dans cet ordre :
1. Royaume-Uni : comptes ONS, meme cadre et meme indicateur, publies depuis 2018
   (cache `ons_pefa_r30.csv`). Les annees anterieures prolongent 2018 par
   l'evolution des GES de chaque branche (flag `e`).
2. Canada : Statistique Canada, tableau 38-10-0096 (cache `statcan_38100096.csv`).
   Un secteur commun a plusieurs branches est reparti au prorata de l'estimation
   JRC (flag `e`). La chimie, confidentielle, est deduite du total. La production
   d'electricite est ecartee, car la source compte les combustibles brules et non
   les pertes : D35 vient du JRC.
3. Autres pays : niveau 2015 recale sur Eurostat, puis evolution annuelle (flag `e`).
   - Niveau : energie nette JRC FIGARO-E3, moins l'energie utilisee comme matiere
     premiere, que R30 exclut (sauf D35, ou le JRC classe ainsi la chaleur
     nucleaire). Un coefficient par branche (Eurostat / JRC sur les pays communs)
     corrige les ecarts restants. H50 et H51 partent des comptes GES et non du JRC,
     qui n'attribue pas navires et avions selon le principe de residence.
   - Evolution : GES de la branche depuis 2015, bornee entre 1/5 et 5. D35 suit les
     pertes de production electrique (Ember, rendements types par source), car le
     nucleaire perd de la chaleur sans emettre.
   - Hors d'Europe, le JRC place dans C21, C22, C31_32 et C33 de l'energie
     industrielle sans branche connue : ces branches sont estimees par leur
     intensite europeenne et l'ecart est reparti dans l'industrie, a total du pays
     inchange.
4. Montenegro et series Eurostat absentes ou ecartees : similarite, avec les seuls
   comptes Eurostat comme donneurs.
Les comptes GES observes doivent donc etre produits avant NRG, comme dans l'ordre
par defaut de `update_obs_accounts()`. La structure par branche reste celle de 2015.
Les totaux ne sont pas cales sur les bilans nationaux : teste sur l'Europe, ce calage
est moins precis que l'evolution retenue (l'energie primaire inclut menages et
matieres premieres).
Le `FIGW1` du JRC inclut AL, ME, MK et RS (environ 1 % de son total).

Pour KNW, WAS et WAT, la repartition d'une activite source entre branches
FIGARO utilise `get_split_base()` (`utils/utils_figaro_data.R`) : la NVA si
toutes ses valeurs sont positives sur la periode pour le pays et l'activite,
sinon la GVA, sinon la production. Les parts ne sont donc jamais negatives.

Pour WAS, la categorie OCDE `T98` (dechets des menages pour compte propre) est
exclue de la table de passage : comme `EP_HH` chez Eurostat, ce sont des dechets
de consommation finale, non rattaches a une branche.

Regle de choix des sources (MAT, WAS) : une seule source par serie, sans
alternance d'une annee a l'autre. Pour MAT (serie pays x categorie de matiere),
Eurostat `env_ac_mfa` (cache `env_ac_mfa_de.csv`, pays europeens) si la serie a
au moins une valeur Eurostat, sinon UNEP ; les annees manquantes sont completees
dans la source retenue par `complete_series()`. Pour WAS (serie pays x branche),
Eurostat si la serie a au moins une valeur Eurostat, sinon OCDE ; les annees
impaires (Eurostat est biennal) sont completees par `complete_series()`.
Le Royaume-Uni (`UK` chez Eurostat, 2010-2018) est rattache a `GB`. Les donnees
OCDE de la Russie, erratiques, sont ecartees : la Russie est imputee par
similarite.

Pour MAT, la biomasse est affectee directement par sous-categorie : cultures,
residus de recolte, fourrages et biomasse paturee (et chasse et cueillette
Eurostat, MF143) -> A01 ; bois -> A02 ; peche et autres prelevements aquatiques
(UNEP : prelevements sauvages) -> A03. Les autres categories vont a B.
Le reste du monde FIGARO (`FIGW1`) est calcule en residu : total
mondial UNEP (`World`) moins la somme des pays FIGARO, par categorie de matiere.
Les entites historiques UNEP ramenees au meme code pays (USSR/RU, Sudan
(Former)/SD...) sont agregees.

Pour WAS, les dechets des industries extractives (B) des pays sans donnee sont
estimes a partir de l'extraction UNEP par type de matiere :
`dechets_B = somme(coef_k x extraction_k)` pour les combustibles fossiles, les
minerais metalliques et les mineraux non metalliques. Les coefficients (positifs
ou nuls, sans constante) sont estimes a chaque calcul sur les pays-annees
observes. Ces valeurs sont signalees `e`.

Pour HAZ, le compte mesure l'utilisation de produits dangereux pour la sante ou
l'environnement, en tonnes. La production de chaque pays FIGARO est estimee
(`obs_accounts/haz/haz_production.R`), puis affectee a ses utilisateurs :

1. Champ : codes PRODCOM dont la classe de danger sante ou environnement va de A
   a E (`reference-substances.txt`) ; la classe `0` est exclue. Toutes les unites
   de masse sont retenues (`KG`, `KG_N`, `KG_P2O5`...), sans conversion en masse
   de produit, ce qui redonne le niveau de l'indicateur officiel.
2. UE27 : production totale, usage captif compris. Les valeurs confidentielles
   sont estimees produit par produit, en repartissant l'ecart entre le total UE et
   la somme des pays publies selon le niveau publie le plus proche du pays, ses
   ventes, ou a defaut sa part dans la production C20. Le total annuel est recale
   sur `env_chmhaz` (`PRD`, `HAZ`).
3. Royaume-Uni : ecart UE28 - UE27 jusqu'en 2019, puis modele cale sur les trois
   dernieres annees observees. Albanie, Montenegro et Macedoine du Nord : valeurs
   nationales publiees (nulles ou negligeables).
4. Autres pays (dont Norvege, Serbie et Turquie, presque entierement
   confidentielles) : intensites de l'UE27 appliquees a l'azote (ammoniac), a
   l'azote hors uree (nitrates) et au P2O5 (phosphates) produits selon FAOSTAT, et
   a la production C20 de FIGARO pour les autres produits. Cette derniere partie
   est lissee sur cinq ans centres. `FIGW1` est le monde moins les pays FIGARO.
   La methode par pays est dans `haz_countries.csv`.
5. Affectation : l'usage captif (production totale moins production vendue) va a la
   branche C20 du pays producteur ; les ventes sont reparties selon les achats
   intermediaires de produits C20, domestiques et importes. La somme des comptes
   est egale a la production mondiale (controle bloquant).

Le flag `e` signale les comptes dont plus de la moitie des tonnes provient de
productions estimees. Hors PRODCOM, les niveaux sont des ordres de grandeur : le
modele applique aux pays de l'UE s'ecarte de 27 % en moyenne ponderee des valeurs
PRODCOM, et l'evolution annuelle n'y est pas interpretable. L'ajout d'une annee
revise les deux annees precedentes (lissage).

L'imputation par similarite (`proxy_missing_value_by_similarity()`) rapporte les
indicateurs d'intensite (GHG, MAT, NRG, WAS, WAT) a la production des pays
donneurs, puis applique l'intensite a la production du pays a completer. Les
taux et indices restent imputes en valeur. Lorsque les statistiques structurelles
d'entreprises de l'OCDE ne permettent pas de choisir les pays donneurs, la
methode de repli combine trois criteres, ponderes a parts egales : la part de la
branche dans le PIB, la structure globale de l'economie (ecart entre les parts
de production de toutes les branches) et le niveau de developpement (log du PIB
par habitant en PPA, Banque mondiale, cache `WB_NY.GDP.PCAP.PP.KD.csv`; `FIGW1`
prend l'agregat des pays a revenu faible et intermediaire). Chaque distance est
rapportee a sa mediane parmi les candidats. Un critere non calculable est ignore
et les poids restants sont renormalises (la part dans le PIB l'est lorsque la VA
nette de la branche est negative ou nulle). Le score de similarite est adouci
(`1 / (distance + mediane des 5 plus petites distances)`), pour les deux methodes
de choix des donneurs, afin de ne pas concentrer le poids sur un seul pays.
Les pays donneurs (5 au plus) sont choisis une fois par serie pays x branche,
parmi les pays dont la serie est complete (`complete_series()` est applique
avant). Chaque annee manquante recoit la moyenne ponderee des valeurs (ou
intensites) des donneurs la meme annee ; pour une intensite, si aucun donneur
n'a de production cette annee, la moyenne sur l'ensemble de la periode. Une base
nulle du pays a completer (production pour les intensites, VA nette sinon) donne
la valeur par defaut de l'indicateur (`default_value` : 1 pour IDR, 0 pour les
autres), comme une cellule sans aucun pays donneur ; ce dernier cas est signale
par un avertissement. `min_value` et `max_value` restent des
bornes. Le nombre de processus paralleles se regle par l'option
`similarity_proxy_workers`.

## Comptes tendanciels

La fonction principale est:

```r
build_trd_accounts(indic_i)
```

Elle lit les fichiers `accounts_obs_<indic>.csv`, projette les series jusqu'a
2030 et ecrit:

```text
accounts_trd_<indic>.csv
```

Les projections utilisent les helpers dans `trd_accounts/`, notamment les
simulations Monte Carlo, regressions, Timestral et fallbacks de croissance.
Les modeles retenus sont combines avec des poids inverses a leur erreur. Cette
erreur compare l'historique a une retropolation depuis la derniere observation,
selon l'ecart en annees. Le taux de croissance annuel moyen est calcule sur
l'ecart en annees, y compris pour les series biennales (WAS). La graine
`random_seed` rend les tirages Monte Carlo reproductibles.

Une serie quasi constante n'est pas projetee par les modeles: sa mediane est
reconduite.

### Timestral

[Timestral-5M](https://huggingface.co/mistralai/Timestral-5M) (Mistral AI,
licence Modified MIT) est un modele de prevision de series temporelles ecrit en
Python. Avec `do_use_timestral <- TRUE`, sa prevision mediane est calculee pour
chaque serie. Elle est deterministe.

C'est un modele candidat parmi les autres: elle est retenue ou ecartee selon son
ecart au taux de croissance historique, puis combinee avec un poids inverse a
son erreur. Elle ne remplace jamais la combinaison. Lorsque les observations sont
espacees de plus d'un an (WAS), la prevision suit ce pas et les annees
intermediaires sont interpolees.

**Installation.** Le modele tourne dans un environnement Python 3.12 propre au
projet, dans `timestral/` (environ 1,3 Go). Le setup le cree si
`install_missing_packages <- TRUE`; sinon il s'arrete en indiquant la marche a
suivre. Prerequis: `uv` (`pip install uv`), Git et un acces internet. Les poids du
modele sont telecharges depuis Hugging Face a la premiere prevision, puis
conserves dans le cache de l'utilisateur.

```r
install_timestral()               # installer l'environnement
install_timestral(update = TRUE)  # le recreer
```

Les versions de torch, du package `timestral` et du modele sont figees. En cas de
changement, modifier `trd_accounts/requirements-timestral.txt` et les constantes
`TIMESTRAL_*` de `trd_accounts/utils_timestral_forecasts.R`, puis recreer
l'environnement.

Si Timestral ne se charge pas, le calcul des tendances s'arrete: une bascule
silencieuse changerait les resultats d'un poste a l'autre. Si la prevision d'une
seule serie echoue, un avertissement est emis et les autres modeles sont utilises.

| Fichier | Contenu |
| --- | --- |
| `utils/utils_timestral_environment.R` | Installation et chemin de l'environnement Python. |
| `trd_accounts/utils_timestral_forecasts.R` | Chargement du modele et prevision d'une serie. |
| `trd_accounts/timestral_forecast.py` | Appel du modele en Python. |
| `trd_accounts/requirements-timestral.txt` | Versions figees des dependances Python. |

## Comptes cibles

Les fonctions cibles suivent le format:

```text
build_<indic>_tgt_accounts()
```

Indicateurs cibles actuellement geres:

```r
c("GEQ", "GHG", "KNW", "MAT", "NRG", "SOC", "WAS", "WAT")
```

Les sorties sont ecrites dans:

```text
accounts_tgt_<indic>.csv
```

Les cibles ne concernent que la France et vont jusqu'a l'annee `horizon` des
builders (2030 par defaut). Les coefficients annuels des cibles
MAT/WAS/KNW/NRG (2030) et GEQ/SOC (2050) utilisent la duree entre la derniere
annee observee et l'annee objectif ; les cibles 2030 sont maintenues au-dela.
Par exemple, une base 2024 et une cible 2030 representent six periodes
annuelles, de 2025 a 2030.

La cible GHG France suit la SNBC 3 (trajectoires annuelles par secteur, nettes du
CCS fossile, `tgt_accounts/ghg/snbc3_detail.csv`, feuille "Resultats detailles
GES" du tableur officiel SNBC 3 mise en format long) : cible = derniere
observation x evolution du secteur SNBC
depuis l'annee observee (`snbc3_sector_lines.csv`,
`snbc3_correspondence_table.csv`). Elle n'est pas soumise aux contraintes de
monotonie, la SNBC prevoyant des hausses temporaires pour certains secteurs.

La cible WAS vaut 95 % de l'intensite de 2010 (`value / NVA`), puis les intensites
projetees sont reconverties en volumes avec la NVA de chaque annee.

Apres reprise des tendances pour les pays etrangers, les contraintes de
monotonie (`cummin`/`cummax`) et les bornes par rapport a la base s'appliquent
encore a ces pays. Le resultat final peut donc differer de la tendance. Pour GHG,
la France suit la SNBC 3 sans ces contraintes.

Les comptes IDR observes sont le rapport D9/D1 des salaires nets horaires par
branche :
- France : BTS de l'Insee, salaire annuel net au centre de sa tranche divise par
  les heures. La tranche ouverte (50 000 EUR et plus) recoit la moyenne d'une loi
  de Pareto ajustee par branche A38 et par annee sur les effectifs au-dessus de
  40 000 et 50 000 EUR (`alpha = ln(N40/N50)/ln(1,25)`, moyenne
  `50 000 x alpha/(alpha - 1)`), ou le coefficient national si la queue compte
  moins de 30 salaries ;
- autres pays : `IDR_FR(branche) x coefficient pays`, au minimum 1. Le
  coefficient est le D9/D1 OCDE des salaires bruts a temps plein rapporte a celui
  de la France, interpole entre les annees publiees. Hors OCDE, il vient de
  l'indice ILOSTAT (D9 + D10)/(D1 + D2) relatif a la France, recale sur l'OCDE :
  `coefficient = (indice relatif)^b`, `b` estime en log sur les pays et annees
  couverts par les deux sources.

Les comptes SOC observes mesurent la valeur ajoutee produite en France par les
acteurs d'interet social : administrations publiques, institutions sans but
lucratif, economie sociale et solidaire (ESS) et societes a mission. Les branches
etrangeres valent zero par definition. Pour chaque branche francaise :

```text
part = p + (1 - p) x s
```

- `p` : part non marchande de la production (P13 / P1, tableau des ressources
  Eurostat `naio_10_cp15`) : administrations publiques et ISBLSM. Les annees
  non publiees reprennent la derniere part connue.
- `s` : part de l'ESS et des societes a mission dans la partie marchande :
  - part ESS de la masse salariale privee URSSAF (regime general ; une masse
    salariale totale nulle ou negative donne zero) ;
  - plus les unites hors URSSAF, en effectifs SIRENE (centre de la tranche) :
    ESS du regime agricole (cooperatives agricoles, CUMA, Credit Agricole,
    assurance mutuelle agricole...), societes commerciales de l'ESS (a partir de
    2015) et societes a mission (a partir de 2020) ;
  - pour l'agriculture (A01-A03), absente de l'URSSAF : part SIRENE de l'ESS.

Limites : la situation SIRENE (statut, effectifs) est celle du stock et vaut pour
toutes les annees ; la part non marchande inclut les associations non marchandes,
deja comptees dans l'ESS (legere surestimation, surtout S94, Q87_88 et R) ; les
parts de masse salariale ou d'effectifs servent d'approximation des parts de
valeur ajoutee ; les effectifs des societes a mission sont rarement renseignes
dans SIRENE. Les agrements ESUS ne sont pas suivis : la plupart des entreprises
agreees relevent deja de l'ESS.

Les comptes WAT observes sont exprimes en milliers de metres cubes (`THS_M3`).
La consommation d'eau correspond a l'eau qui n'est pas restituee sans
alteration au milieu de prelevement. Les prelevements propres des sections OCDE
(hors distribution publique, section E) sont donc consommes en totalite, sauf
pour D35 (refroidissement des centrales) : 3 %, valeur francaise (environ 12 %
des 4,1 Md m3 consommes, SDES/MTE 2010-2019, rapportes aux prelevements; 97 %
restitues selon EDF) appliquee a tous les pays. `coefficients_consommation.csv`
(facteurs de consommation de France Strategie, 2024) est conserve comme archive
et n'est plus lu.
L'eau prelevee pour la distribution publique (section E) est repartie : 20,8 %
de pertes affectees a E36 (SISPEA, rapport 2024, rendement de 79,2 %), 20 %
fournis aux activites economiques (France Strategie, 2024, note n° 136) et
repartis entre branches au prorata de leurs achats de E36 national (entrees
intermediaires FIGARO, hors achats de E36), le reste (menages) hors comptes de
branches. Ces parts francaises s'appliquent a tous les pays.
Pour les pays absents des donnees OCDE sur toute la periode (Chine, Inde,
Indonesie, `FIGW1`, etc.), les prelevements viennent d'AQUASTAT (FAO, via l'API de la Banque
mondiale, cache `WB_AQUASTAT_WATER_WITHDRAWAL.csv`) : agriculture -> section A,
39 % des prelevements industriels -> sections B, C et F (part mediane hors
energie des pays OCDE, 2015-2019 ; les prelevements industriels AQUASTAT
incluent le refroidissement des centrales), usages municipaux -> reseau de
distribution. La consommation de D35 y est estimee a 1 m3 par MWh thermique
(charbon, gaz, autres fossiles, nucleaire, bioenergie ; Ember, cache
`ember_generation_yearly.csv`), valeur francaise coherente avec le coefficient
de 3 %. Les services (GTU) n'ont pas de prelevements propres dans ce cas.
`FIGW1` est calcule en residu (monde - pays FIGARO). Ces valeurs sont signalees
`e`. Les valeurs AQUASTAT sont souvent prolongees a l'identique d'une annee a
l'autre. Les pays presents dans l'OCDE pour une partie des annees seulement
(Etats-Unis : 2010, 2015, 2020) restent sur l'OCDE, completee par
interpolation et extrapolation.
`estimate_ghg_from_edgar()` retourne des milliers de tonnes equivalent CO2
(`THS_TCO2E`); le builder GHG multiplie ces valeurs par 1 000 pour produire les
comptes observes en tonnes equivalent CO2 (`TCO2E`).

## Orchestration

Les fonctions d'orchestration sont dans `scripts/workflows.R`:

```r
update_obs_accounts()
update_trd_accounts()
update_tgt_accounts()
```

Exemple:

```r
source("scripts/setup.R")

update_obs_accounts(
  indics = default_indics,
  write_output = TRUE,
  verbose = TRUE
)
update_trd_accounts(
  indics = default_indics,
  do_clean_outliers = do_clean_outliers,
  write_output = TRUE,
  verbose = TRUE
)
```

`write_output` remplace `do_update` et controle uniquement les CSV de resultats.
Les builders de comptes enregistrent eux-memes leurs sorties une seule fois;
`update_footprints()` enregistre les empreintes. Avec `FALSE`, les calculs se
poursuivent sans sauvegarder les resultats. Les caches de sources et de modeles
restent independants de cette option.

Les tendances, cibles et footprints lisent les CSV amont dans `output_dir`:
conserver `write_output = TRUE` pour une production complete utilisant les
nouveaux comptes. Pour un calcul isole avec `FALSE`, ces entrees doivent deja
exister et correspondent aux dernieres sorties enregistrees.

`do_clean_outliers` est transmis uniquement aux tendances. Avec `FALSE`, le
nettoyage FBI est ignore. Regler aussi cette option dans `config/config.R`
avant le setup pour ne pas exiger la dependance `fbi`.

`use_timestral` est aussi propre aux tendances. Par defaut, il reprend
`do_use_timestral`; `update_trd_accounts(use_timestral = FALSE)` calcule les
tendances sans Timestral.

`update_disaggregated_footprints()` transmet `write_output` a la compilation
finale, qui retourne la table et n'ecrit `nace_a732_fpt.csv` que si l'option est
activee. Les CSV intermediaires EEIO restent necessaires a cette compilation.

## Donnees FIGARO

Les donnees FIGARO locales sont chargees depuis `data_figaro`.

Avant la premiere execution, creer les dossiers et utiliser le telechargement
public. Les annees ci-dessous couvrent les valeurs par defaut des builders:

```r
for (path in c(download_dir, output_dir, figaro_data_dir, "data_temp")) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
}
load_figaro_data_from_remote(years = 2010:2030, verbose = TRUE)
```

`load_figaro_data_from_remote()` obtient les liens de telechargement depuis
`https://api.sinese.fr/v2/figarodata/`. Pour chaque annee, il telecharge les
agregats principaux, consommations intermediaires, consommations de capital et
achats de marchandises du commerce (facultatifs : un fichier indisponible donne un
avertissement), puis le fichier commun `figaro_na_prices.parquet`. Il ecrit dans `data_figaro`
et remplace les fichiers demandes s'ils existent deja. Aucun acces a la base de
donnees n'est necessaire. Un sous-ensemble d'annees suffit pour un calcul isole, comme
l'exemple ECO 2024 du README; les tendances necessitent aussi les annees futures.

Fonctions principales:

| Fonction | Role |
| --- | --- |
| `load_figaro_data_from_remote(years, verbose)` | Telecharge les fichiers FIGARO publics. |
| `load_local_figaro_main_aggregates(year_i)` | Charge les agregats principaux FIGARO. |
| `load_local_figaro_intermediate_inputs(year_i)` | Charge les consommations intermediaires FIGARO. |
| `load_local_figaro_capital_use(year_i)` | Charge les consommations de capital fixe. |

Le telechargement public ci-dessus prepare les fichiers utilises par les
lecteurs et les builders du depot.

## Footprints

La fonction principale est:

```r
build_footprints(serie_id, verbose = FALSE)
```

Exemple:

```r
footprints <- build_footprints(
  serie_id = "ghg_obs",
  verbose = TRUE
)
```

Pour chaque annee, `build_footprints()`:

1. charge les donnees FIGARO;
2. construit les matrices intermediaires;
3. calcule ou recharge l'inverse de Leontief;
4. applique les vecteurs d'impacts directs;
5. produit les footprints par pays, branche et agregat;
6. retourne les footprints en memoire.

Agregats produits, en deux variantes :

| Agregat | Empreinte par euro de |
| --- | --- |
| `PRD` | production |
| `IC` | consommations intermediaires |
| `CFC` | consommation de capital fixe |
| `NVA`, `GVA` | valeur ajoutee nette, brute |

- `_MC` (macro-coherent) : les achats d'une branche a elle-meme sont retires, les
  impacts s'additionnent sans double compte.
- `_UC` (unit-coherent) : ces achats sont conserves ; a utiliser pour comparer une
  entreprise a sa branche.

Les empreintes `_UC` incluent les marchandises (biens achetes pour la revente), de
la meme facon pour toutes les branches, comme dans les comptes d'une entreprise :
- `IC_UC` couvre les consommations intermediaires et les marchandises ;
- `PRD_UC` couvre les impacts directs et amont (consommations intermediaires,
  capital fixe, marchandises), par euro de chiffre d'affaires (production +
  marchandises ; egal a la production sans marchandises).

Avec `MER` les achats de marchandises, `MER_UC` leur empreinte (moyenne des
`PRD_UC` des fournisseurs, ponderee par les achats) et `D` les impacts directs de
la branche :

```text
IC_UC  = (IC_UC x IC + MER_UC x MER) / (IC + MER)
PRD_UC = (IC_UC x IC + MER_UC x MER + CFC_UC x CFC + D) / (PRD + MER)
GVA_UC = (CFC_UC x CFC + D) / GVA
```

Les impacts directs entrent tels quels dans `PRD_UC` et `GVA` (`NVA_UC x NVA = D`
si la NVA est positive), et restent donc comptes pour une branche a NVA negative.

Un fournisseur qui revend lui-meme des marchandises les inclut dans son `PRD_UC`.
Le systeme est resolu sur toutes les branches par une inverse de type Leontief :
`p = (I - S)^-1 b`, avec `b` l'empreinte sans marchandises par euro de chiffre
d'affaires et `S` la part du chiffre d'affaires de chaque acheteur (ligne) achetee
en marchandises a chaque fournisseur (colonne).

Les marchandises restent hors de la matrice `Z` et de l'inverse de Leontief
principale, car FIGARO les compte deja comme ventes du producteur a l'utilisateur :
les empreintes `_MC` ne changent pas. Les montants sont lus dans
`figaro_merchandise_purchases_<annee>.parquet` (aujourd'hui, seul le commerce, G45,
G46 et G47, y a des achats ; sa production FIGARO est sa marge). Sans ce fichier,
la matrice des marchandises est nulle et les `_UC` sont calculees sans elles.
Hors Eurostat, les montants de marchandises sont estimes par un ratio moyen :
niveaux indicatifs.

Montants, valeurs non definies et `TOTAL` :

- chaque empreinte se rapporte au montant utilise dans le calcul : production,
  consommations intermediaires, CFC, puis NVA et VA brute recalculees et bornees
  a 0 ; chiffre d'affaires (production + marchandises) pour `PRD_UC`,
  consommations intermediaires + marchandises pour `IC_UC` ;
- une empreinte est non definie (`NA`, flag `z`) si ce montant est nul. Pour les
  taux et les indices, l'empreinte de la VA brute est aussi non definie si la NVA
  est negative : la CFC depasse alors la VA brute et la part n'a pas de sens ;
- le `TOTAL` d'un pays est la moyenne des branches ponderee par ces memes montants
  (les branches non definies ont un poids nul) ; il est non defini si aucune
  branche n'a de montant positif ;
- les valeurs sont arrondies en dernier (`defaultprecision`) : le `TOTAL` et les
  flags sont calcules sur les valeurs exactes. Une valeur positive arrondie a 0
  porte le flag `n`.

Flags des footprints, par priorite : `z` (non defini), `f` (series tendancielles
et cibles), `p` (annees provisoires), `n` (positif arrondi a 0), vide sinon.

Pour calculer et enregistrer les series observees, tendancielles et cibles
disponibles d'un indicateur:

```r
update_footprints(indics = "GHG", write_output = TRUE, verbose = TRUE)
```

L'inverse de Leontief est cachee dans:

```text
data_temp/figaro_inverse_leontief_<year>.parquet
```

Logique de cache:

1. la matrice est recalculee puis enregistree si le fichier ou son empreinte
   `figaro_inverse_leontief_<year>.inputs.txt` manque, ou si cette empreinte
   (version de la methode et sommes md5 des trois fichiers FIGARO de l'annee)
   ne correspond plus aux fichiers presents;
2. dans tous les cas, la matrice est ensuite rechargee depuis le fichier.

Le remplacement des fichiers FIGARO d'une annee entraine donc le recalcul de
son inverse de Leontief, sans purge manuelle.

Colonnes principales des footprints:

| Colonne | Description |
| --- | --- |
| `serie_id` | Serie source, par exemple `ghg_obs`. |
| `country` | Code pays FIGARO. |
| `industry` | Branche FIGARO ou `TOTAL`. |
| `year` | Annee. |
| `aggregate` | Agregat economique. |
| `value` | Valeur de footprint. |
| `unit` | Unite definie dans `metadata/metadata_indics.csv`. |
| `flag` | Flag de qualite (`z`, `f`, `p`, `n`, voir plus haut). |
| `lastupdate` | Date de production. |
| `indic` | Indicateur conserve en fin de tableau par le builder, absent des CSV. |

## Dossier db

Le dossier `db/` contient la connexion a la base de donnees de La Societe
Nouvelle et les fonctions d'export des CSV produits. Ces exports sont lances
separement : aucun calcul ni workflow ne les declenche. Les identifiants de
connexion sont lus dans des variables d'environnement et ne doivent pas figurer
dans le depot, ni dans `config/config.R`.

## Desagregation A*732

`update_disaggregated_footprints(year_i = 2022, write_output = TRUE)` prepare
les modeles EEIO, puis appelle `build_disaggregated_footprints()`. Le resultat
final est enregistre dans `disaggregation/data_temp/nace_a732_fpt.csv`.
Le dossier `disaggregation/data_temp` doit exister avant le lancement.

La compilation utilise les poids suivants selon `accuracy_mapping_a732`:

| Niveau | Poids |
| --- | --- |
| 1 | 8 |
| 2 | 5 |
| 3 | 2 |
| 4 (FIGARO) | 1 |

Les niveaux 5 et suivants sont exclus. L'empreinte agregee et la precision
rapportee utilisent ces memes poids. Les contraintes de millesime restent
propres aux modeles; le traitement conserve notamment une annee de prix 2022.

## Fonctions utiles

| Famille | Fonctions |
| --- | --- |
| Setup | `source("scripts/setup.R")` |
| Configuration | `config/config.R` |
| Observations | `build_<indic>_obs_accounts()` |
| Tendances | `build_trd_accounts()`, `install_timestral()` |
| Cibles | `build_<indic>_tgt_accounts()` |
| Orchestration | `update_obs_accounts()`, `update_trd_accounts()`, `update_tgt_accounts()` |
| Footprints | `build_footprints()` |
| FIGARO | `load_local_figaro_main_aggregates()`, `load_local_figaro_intermediate_inputs()` |
| Nettoyage | `clean_outliers()`, `proxy_missing_value_by_similarity()` |

## Points d'attention

- Les dossiers et chemins du projet sont en minuscules.
- Les scripts supposent un lancement depuis la racine du projet ou via
  `scripts/main.R`, qui repositionne le working directory.
- Les gros calculs de footprints dependent fortement du cache FIGARO et du
  cache de l'inverse de Leontief.
