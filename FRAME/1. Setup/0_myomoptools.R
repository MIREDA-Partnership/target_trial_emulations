############################################################################################
##                 Create a local package for OMOP functions in Duckdb                    ##
############################################################################################
## Ensure you have Rtools installed on your system before you start
# Check for and load required packages for creating this local package
pkg_path <- file.path(
  "P:",
  Sys.getenv("USERNAME"),
  "Projects/myomoptools"
)

library(roxygen2)

if (!dir.exists(pkg_path)) {
  dir.create(pkg_path, recursive = TRUE, showWarnings = FALSE)
}
# Create subdirectory for R scripts for each function to be saved in
dir.create(file.path(pkg_path, "R"), showWarnings = FALSE)

############################################################################################
##                  Start creating scripts to write the R functions                       ##
############################################################################################
# ------------------------------------------------------------------------------------------
# A. Keyword search -- find standard concepts matching a term
# ------------------------------------------------------------------------------------------
writeLines(
  con = file.path(pkg_path, "R/find_concepts.R"),
  text = '
#\' Search for concepts using keywords
#\'
#\' Look for concepts within the OMOP CDM using keyword searches within the concept_name
#\' fields of vocabulary.
#\'
#\' @return A lazy table of standard concepts and their concept_ids, etc. Call
#\'   collect() when ready to materialise
#\'
#\' @param cdm A CDM reference object exposing cdm$concept, cdm$concept_ancestor and
#\'   cdm$concept_relationship as lazy tables. Where cdm contains a list of
#\'   tbl(duckdb_conn, table_name)
#\' @param keyword A quoted keyword search term e.g. \'diabetes\'
#\' @param domain OMOP domain name e.g. \'Condition\', \'Drug\'
#\' @param vocab_id Name of specific vocabulary dictionary e.g. \'RxNorm\'
#\' @param standard_only Logical; if TRUE, restrict to standard concepts (standard_concept == "S")
#\'
#\' @examples
#\' \\dontrun{
#\'   diabetes_concepts <- find_concepts(cdm, "diabetes", domain = "Condition")
#\'   metformin_rxnorm  <- find_concepts(cdm, "metformin", vocab_id = "RxNorm")
#\' }
#\'
#\' @importFrom dplyr filter select
#\' @importFrom stringr str_detect
#\' @export
find_concepts <- function(cdm, # [FIXED] removed invalid default "cdm"
                          keyword,
                          domain        = NULL,
                          vocab_id      = NULL,
                          standard_only = TRUE) {

  q <- cdm$concept |>
    dplyr::filter(stringr::str_detect(tolower(concept_name), tolower(keyword))) # [FIXED]

  if (standard_only)      q <- q |> dplyr::filter(standard_concept == "S") # [FIXED]
  if (!is.null(domain))   q <- q |> dplyr::filter(domain_id == domain) # [FIXED]
  if (!is.null(vocab_id)) q <- q |> dplyr::filter(vocabulary_id == vocab_id) # [FIXED] domain_id -> vocabulary_id

  q |>
    dplyr::select( # [FIXED]
      concept_id, concept_name, domain_id, vocabulary_id, concept_class_id, concept_code,
      standard_concept, valid_end_date
    )
}
  '
)

# ------------------------------------------------------------------------------------------
# B. Descendant concepts -- all children/grandchildren via CONCEPT_ANCESTOR
# ------------------------------------------------------------------------------------------
writeLines(
  con = file.path(pkg_path, "R/get_descendants.R"),
  text = '
#\' Find descendants of a specific concept_id
#\'
#\' Specify a concept_id within OMOP CDM to find ALL its descendants - including children,
#\' grandchildren and so on
#\'
#\' @return A lazy table of descendant concepts and their details. Call collect() when ready
#\'   to materialise
#\'
#\' @param cdm A CDM reference object exposing cdm$concept, cdm$concept_ancestor and
#\'   cdm$concept_relationship as lazy tables. Where cdm contains a list of
#\'   tbl(duckdb_conn, table_name)
#\' @param root_concept_id Concept_id for which you want to see descendants
#\' @param min_sep Minimum level of descendant separation
#\' @param max_sep Maximum level of descendant separation - leave NULL for all
#\'
#\' @examples
#\' \\dontrun{
#\' # Example: All descendants of Type 2 diabetes mellitus
#\'   t2dm_descendants <- get_descendants(cdm, 201826)
#\' }
#\'
#\' @importFrom dplyr filter inner_join select
#\' @export
get_descendants <- function(cdm, # [FIXED] removed invalid default "cdm"
                            root_concept_id,
                            min_sep = 1L,
                            max_sep = NULL) {
  q <- cdm$concept_ancestor |>
    dplyr::filter( # [FIXED]
      ancestor_concept_id      == root_concept_id,
      min_levels_of_separation >= min_sep
    )

  if (!is.null(max_sep)) {
    q <- q |> dplyr::filter(min_levels_of_separation <= max_sep) # [FIXED]
  }

  q |>
    dplyr::inner_join( # [FIXED]
      cdm$concept |> dplyr::select(concept_id, concept_name, domain_id, vocabulary_id, concept_code), # [FIXED]
      by = c("descendant_concept_id" = "concept_id")
    ) |>
    dplyr::select( # [FIXED]
      descendant_concept_id,
      concept_name,
      domain_id,
      vocabulary_id,
      concept_code,
      min_levels_of_separation,
      max_levels_of_separation
    )
}
  '
)

# ------------------------------------------------------------------------------------------
# C. Ancestor concepts -- walk UP the hierarchy
# ------------------------------------------------------------------------------------------
writeLines(
  con = file.path(pkg_path, "R/get_ancestors.R"),
  text = '
#\' Find ancestors of a specific concept_id
#\'
#\' Specify a concept_id within OMOP CDM to find its ancestor concepts
#\'
#\' @return A lazy table of ancestor concepts and their details. Call collect() when ready to
#\'   materialise
#\'
#\' @param cdm A CDM reference object exposing cdm$concept, cdm$concept_ancestor and
#\'   cdm$concept_relationship as lazy tables. Where cdm contains a list of
#\'   tbl(duckdb_conn, table_name)
#\' @param leaf_concept_id Concept_id for which you want to see ancestors
#\' @param max_sep Specify the number of degrees of separation for ancestors - leave as NULL
#\'   for ALL ancestors
#\'
#\' @examples
#\' \\dontrun{
#\' # Example:
#\'   t2dm_ancestors <- get_ancestors(cdm, 201826, max_sep = 3L)
#\' }
#\'
#\' @importFrom dplyr filter inner_join select
#\' @export
get_ancestors <- function(cdm, leaf_concept_id, max_sep = NULL) { # [FIXED] cem -> cdm, removed "cdm" default

  q <- cdm$concept_ancestor |>
    dplyr::filter( # [FIXED]
      descendant_concept_id    == leaf_concept_id,
      min_levels_of_separation >= 1L
    )

  if (!is.null(max_sep)) {
    q <- q |> dplyr::filter(min_levels_of_separation <= max_sep) # [FIXED]
  }

  q |>
    dplyr::inner_join( # [FIXED]
      cdm$concept |> dplyr::select(concept_id, concept_name, domain_id, vocabulary_id, concept_code), # [FIXED]
      by = c("ancestor_concept_id" = "concept_id")
    ) |>
    dplyr::select( # [FIXED]
      ancestor_concept_id,
      concept_name,
      domain_id,
      vocabulary_id,
      concept_code,
      min_levels_of_separation
    )
}
  '
)

# ------------------------------------------------------------------------------------------
# D. Source code -> standard OMOP mapping
#    Supports Read v2 ("Read"), CTV3 ("CTV3"), ICD10 ("ICD10"), ICD-10-CM ("ICD10CM"),
#    MedDRA ("MedDRA"), etc
# ------------------------------------------------------------------------------------------
writeLines(
  con = file.path(pkg_path, "R/map_source_to_standard.R"),
  text = '
#\' Map a source code to its standard OMOP concept_id
#\'
#\' Takes either a keyword or a source code and maps it to the OMOP standard concept_id
#\' equivalent
#\'
#\' @return A lazy table of concept mapped terms, ids, etc. Call collect() when ready to
#\'   materialise
#\'
#\' @param cdm A CDM reference object exposing cdm$concept, cdm$concept_ancestor and
#\'   cdm$concept_relationship as lazy tables. Where cdm contains a list of
#\'   tbl(duckdb_conn, table_name)
#\' @param source_vocab_id The vocabulary for the code to map e.g. \'Read\'
#\' @param keyword Specify keyword to search for
#\' @param source_code Code from the source specified in the source_vocab_id
#\'
#\' @examples
#\' \\dontrun{
#\'   read2diabetes    <- map_source_to_standard(cdm, "Read",  keyword = "diabetes")
#\'   icd10diabetes    <- map_source_to_standard(cdm, "ICD10", keyword = "diabetes")
#\'   single_read_code <- map_source_to_standard(cdm, "Read",  source_code = "C10E.00")
#\' }
#\'
#\' @importFrom dplyr filter inner_join select
#\' @importFrom stringr str_detect
#\' @export
map_source_to_standard <- function(cdm, # [FIXED] removed invalid default "cdm"
                                   source_vocab_id,
                                   keyword     = NULL,
                                   source_code = NULL) {
  src <- cdm$concept |>
    dplyr::filter(vocabulary_id == source_vocab_id) # [FIXED]

  if (!is.null(keyword)) {
    src <- src |>
      dplyr::filter(stringr::str_detect(tolower(concept_name), tolower(keyword))) # [FIXED]
  }

  if (!is.null(source_code)) {
    src <- src |> dplyr::filter(concept_code == source_code) # [FIXED]
  }

  src |>
    dplyr::inner_join( # [FIXED]
      cdm$concept_relationship |> dplyr::filter(relationship_id == "Maps to"), # [FIXED]
      by = c("concept_id" = "concept_id_1")
    ) |>
    dplyr::inner_join( # [FIXED]
      cdm$concept |>
        dplyr::select( # [FIXED]
          standard_concept_id   = concept_id,
          standard_concept_name = concept_name,
          standard_domain       = domain_id,
          standard_vocab        = vocabulary_id,
          standard_code         = concept_code
        ),
      by = c("concept_id_2" = "standard_concept_id") # [FIXED] standcard_concept_id -> standard_concept_id
    ) |>
    dplyr::select( # [FIXED]
      source_concept_id   = concept_id,
      source_concept_name = concept_name,
      source_code         = concept_code,
      standard_concept_id = concept_id_2,
      standard_concept_name,
      standard_domain,
      standard_vocab,
      standard_code
    )
}
  '
)

# ------------------------------------------------------------------------------------------
# E. Reverse lookup -- standard concept -> all source codes that map to it
# ------------------------------------------------------------------------------------------
writeLines(
  con = file.path(pkg_path, "R/get_source_codes.R"),
  text = '
#\' Retrieves source codes from standard OMOP concept_ids
#\'
#\' Takes a standard OMOP concept_id and returns a list of source codes to which it maps.
#\' Allows you to give a specific source vocabulary if you do not wish to retrieve all
#\'
#\' @return A lazy table of source codes and terms which map to the specified code.
#\'   Call collect() when ready to materialise
#\'
#\' @param cdm A CDM reference object exposing cdm$concept, cdm$concept_ancestor and
#\'   cdm$concept_relationship as lazy tables. Where cdm contains a list of
#\'   tbl(duckdb_conn, table_name)
#\' @param standard_concept_id A concept_id which is "Standard"
#\' @param source_vocab_id The vocabulary_id for the source data required e.g. "ICD10"
#\'
#\' @examples
#\' \\dontrun{
#\'     t2dm_all_sources <- get_source_codes(cdm, 201826)
#\'     t2dm_read_only   <- get_source_codes(cdm, 201826, source_vocab_id = "Read")
#\' }
#\'
#\' @importFrom dplyr filter inner_join select
#\' @export
get_source_codes <- function(cdm, # [FIXED] removed invalid default "cdm"
                             standard_concept_id,
                             source_vocab_id = NULL) {
  q <- cdm$concept_relationship |>
    dplyr::filter( # [FIXED]
      concept_id_2    == standard_concept_id, # [FIXED] stancard_concept_id -> standard_concept_id
      relationship_id == "Maps to"
    ) |>
    dplyr::inner_join( # [FIXED]
      cdm$concept |> dplyr::select(concept_id, concept_name, vocabulary_id, concept_code), # [FIXED]
      by = c("concept_id_1" = "concept_id")
    )

  if (!is.null(source_vocab_id)) { # [FIXED] source_vocabulary_id -> source_vocab_id
    q <- q |> dplyr::filter(vocabulary_id == source_vocab_id) # [FIXED]
  }

  q |>
    dplyr::select( # [FIXED]
      source_concept_id   = concept_id_1,
      source_concept_name = concept_name,
      source_vocab        = vocabulary_id,
      source_code         = concept_code
    )
}
  '
)

# ------------------------------------------------------------------------------------------
# F. Concept synonyms -- all alternative names for a concept
# ------------------------------------------------------------------------------------------
writeLines(
  con = file.path(pkg_path, "R/get_synonyms.R"),
  text = '
#\' Alternative names for a concept
#\'
#\' Supply any concept_id and return a table with all the synonyms that match it
#\' along with their language_concept_id, and concept_synonym_name
#\'
#\' @return A lazy table of all related synonyms to the concept_id specified. Call collect()
#\'   when ready to materialise
#\'
#\' @param cdm A CDM reference object exposing cdm$concept, cdm$concept_ancestor and
#\'   cdm$concept_relationship as lazy tables. Where cdm contains a list of
#\'   tbl(duckdb_conn, table_name)
#\' @param concept_ids The concept_id(s) for which you want to retrieve synonyms
#\'
#\' @examples
#\' \\dontrun{
#\'     t2dm_synonyms <- get_synonyms(cdm, 201826)
#\' }
#\'
#\' @importFrom dplyr filter inner_join select
#\' @export
get_synonyms <- function(cdm, concept_ids) { # [FIXED] removed invalid default "cdm"
  cdm$concept_synonym |>
    dplyr::filter(concept_id %in% .env$concept_ids) |> # [FIXED] cdm$concept_id -> concept_id
    dplyr::inner_join( # [FIXED]
      cdm$concept |> dplyr::select(concept_id, concept_name, vocabulary_id), # [FIXED]
      by = "concept_id"
    ) |>
    dplyr::select(concept_id, concept_name, concept_synonym_name, language_concept_id) # [FIXED]
}
  '
)

# ------------------------------------------------------------------------------------------
# G. Drugs - find all standard RxNorm Extension (DM+D) drugs for an RxNorm \'Ingredient\'
# ------------------------------------------------------------------------------------------
writeLines(
  con = file.path(pkg_path, "R/get_drugs_list.R"),
  text = r"(
#\' Retrieve RxNorm Extension (dm+d) drug concepts from an OMOP CDM
#\'
#\' @param cdm A CDM reference object exposing cdm$concept, cdm$concept_ancestor and
#\'   cdm$concept_relationship as lazy tables. Where cdm contains a list of
#\'   tbl(duckdb_conn, table_name)
#\' @param ingredients Character vector of RxNorm ingredient names. Case-insensitive
#\' @param dose_form_groups Character vector of RxNorm Dose Form Group names to
#\'   restrict to (e.g. c("Oral Product", "Inhalation Product")), or "ALL" to apply
#\'   no dose form filter. Case-insensitive. Child dose form groups are automatically
#\'   included via the concept hierarchy
#\' @param combination Controls which ingredient profiles are retained:
#\'   "single_only"  - Exactly one ingredient; must be one of those specified
#\'   "any"          - At least one specified ingredient present; co-ingredients from
#\'                    outside the list are permitted.
#\'   "specified_only" - Every ingredient in the product must come from the specified list.
#\'                    Combinations between specified ingredients are allowed (e.g.
#\'                    nifedipine + labetalol if both are specified); combinations with
#\'                    any outside ingredient are excluded
#\'
#\' @examples
#\' \\dontrun{
#\'     # Single oral ingredient - the original use case
#\'     oral_nifedipine <- get_drugs_list(
#\'       cdm              = cdm,
#\'       ingredients      = "nifedipine",
#\'       dose_form_groups = "Oral Product",
#\'       combination      = "single_only")
#\'
#\'     # Both ingredients, oral, single products only
#\'     oral_mono <- get_drugs_list(
#\'       cdm              = cdm,
#\'       ingredients      = c("nifedipine", "labetalol"),
#\'       dose_form_groups = "Oral Product",
#\'       combination      = "single_only")
#\'
#\'     # Allow nifedipine+labetalol combinations but not nifedipine+atenolol
#\'     oral_specified_combos <- get_drugs_list(
#\'       cdm              = cdm,
#\'       ingredients      = c("nifedipine", "labetalol"),
#\'       dose_form_groups = "Oral Product",
#\'       combination      = "specified_only")
#\'
#\'     # All dose forms, any co-ingredients
#\'     all_forms_any <- get_drugs_list(
#\'       cdm              = cdm,
#\'       ingredients      = c("nifedipine", "labetalol"),
#\'       dose_form_groups = "ALL",
#\'       combination      = "any")
#\'
#\'     # Materialise when ready
#\'     results <- oral_mono |> collect()
#\' }
#\'
#\' @return A lazy table with columns concept_id, concept_name, concept_class_id,
#\'         vocabulary_id. Call collect() when ready to materialise
#\'
#\' @importFrom dplyr distinct filter group_by inner_join select semi_join summarise
#\' @export
get_drugs_list <- function(
  cdm, # [FIXED] cdm = cdm -> cdm
  ingredients,
  dose_form_groups = "ALL",
  combination = c("single_only", "any", "specified_only")
) {
  combination <- match.arg(combination)

  ingredients_lc      <- tolower(ingredients)
  dose_form_groups_lc <- if (!identical(dose_form_groups, "ALL")) tolower(dose_form_groups)

  # 1. Target RxNorm ingredient concepts
  target_ingredients <- cdm$concept |>
    dplyr::filter( # [FIXED]
      tolower(concept_name) %in% .env$ingredients_lc,
      vocabulary_id    == "RxNorm",
      concept_class_id == "Ingredient", # [FIXED] concept_calss_id -> concept_class_id
      standard_concept == "S",
      is.na(invalid_reason)
    ) |>
    dplyr::select(ingredient_concept_id = concept_id, ingredient_name = concept_name) # [FIXED]

  # 2. All RxNorm descendants of those ingredients
  rxnorm_descendants <- cdm$concept_ancestor |>
    dplyr::inner_join( # [FIXED]
      target_ingredients,
      by = c("ancestor_concept_id" = "ingredient_concept_id")
    ) |>
    dplyr::inner_join( # [FIXED]
      cdm$concept |>
        dplyr::filter(vocabulary_id == "RxNorm", is.na(invalid_reason)) |> # [FIXED] = -> ==
        dplyr::select(concept_id), # [FIXED]
      by = c("descendant_concept_id" = "concept_id")
    ) |>
    dplyr::select(rxnorm_bridge_id = descendant_concept_id, ingredient_name) # [FIXED]

  # 3. Optionally restrict bridge to specified dose form groups
  if (!identical(dose_form_groups, "ALL")) {
    dfg_descendants <- cdm$concept |>
      dplyr::filter( # [FIXED]
        tolower(concept_name) %in% .env$dose_form_groups_lc,
        concept_class_id == "Dose Form Group",
        vocabulary_id    == "RxNorm"
      ) |>
      dplyr::select(ancestor_concept_id = concept_id) |> # [FIXED]
      dplyr::inner_join( # [FIXED]
        cdm$concept_ancestor |>
          dplyr::select(ancestor_concept_id, descendant_concept_id), # [FIXED]
        by = "ancestor_concept_id"
      ) |>
      dplyr::select(dfg_concept_id = descendant_concept_id) # [FIXED]

    rxnorm_bridge <- rxnorm_descendants |>
      dplyr::inner_join( # [FIXED]
        cdm$concept_relationship |>
          dplyr::filter(relationship_id == "Has dose form group", # [FIXED]
                        is.na(invalid_reason)) |>
          dplyr::inner_join(dfg_descendants, # [FIXED]
                             by = c("concept_id_2" = "dfg_concept_id")) |>
          dplyr::select(concept_id_1), # [FIXED]
        by = c("rxnorm_bridge_id" = "concept_id_1")
      ) |>
      dplyr::distinct() # [FIXED]
  } else {
    rxnorm_bridge <- rxnorm_descendants |> dplyr::distinct() # [FIXED]
  }

  # 4. RxNorm Extension (dm+d) descendants of bridge concepts
  rxnorm_ext_candidates <- cdm$concept_ancestor |>
    dplyr::inner_join( # [FIXED]
      rxnorm_bridge,
      by = c("ancestor_concept_id" = "rxnorm_bridge_id")
    ) |>
    dplyr::inner_join( # [FIXED]
      cdm$concept |>
        dplyr::filter(vocabulary_id == "RxNorm Extension", is.na(invalid_reason)) |> # [FIXED]
        dplyr::select(concept_id, concept_name, concept_class_id, vocabulary_id), # [FIXED]
      by = c("descendant_concept_id" = "concept_id")
    ) |>
    dplyr::select( # [FIXED]
      concept_id = descendant_concept_id, concept_name, concept_class_id, vocabulary_id,
      ingredient_name
    ) |>
    dplyr::distinct() # [FIXED]

  # 5. Ingredient combination filter
  rxnorm_std_ingredients <- cdm$concept |>
    dplyr::filter( # [FIXED]
      vocabulary_id    == "RxNorm",
      concept_class_id == "Ingredient",
      standard_concept == "S"
    ) |>
    dplyr::select(ancestor_concept_id = concept_id) # [FIXED]

  if (combination == "any") {
    result <- rxnorm_ext_candidates
  } else if (combination == "single_only") {
    mono_ids <- cdm$concept_ancestor |>
      dplyr::semi_join( # [FIXED]
        rxnorm_ext_candidates,
        by = c("descendant_concept_id" = "concept_id")
      ) |>
      dplyr::inner_join(rxnorm_std_ingredients, by = "ancestor_concept_id") |> # [FIXED]
      dplyr::group_by(descendant_concept_id) |> # [FIXED]
      dplyr::summarise(n_ingredients = dplyr::n(), .groups = "drop") |> # [FIXED]
      dplyr::filter(n_ingredients == 1L) |> # [FIXED]
      dplyr::select(concept_id = descendant_concept_id) # [FIXED]

    result <- rxnorm_ext_candidates |>
      dplyr::semi_join(mono_ids, by = "concept_id") # [FIXED]
  } else { # specified_only
    n_total_ingredients <- cdm$concept_ancestor |>
      dplyr::semi_join( # [FIXED]
        rxnorm_ext_candidates,
        by = c("descendant_concept_id" = "concept_id")
      ) |>
      dplyr::inner_join(rxnorm_std_ingredients, by = "ancestor_concept_id") |> # [FIXED]
      dplyr::group_by(descendant_concept_id) |> # [FIXED]
      dplyr::summarise(n_total = dplyr::n(), .groups = "drop") # [FIXED]

    n_specified_ingredients <- cdm$concept_ancestor |>
      dplyr::semi_join( # [FIXED]
        rxnorm_ext_candidates,
        by = c("descendant_concept_id" = "concept_id") # [FIXED] descendat_concept_id -> descendant_concept_id
      ) |>
      dplyr::inner_join( # [FIXED]
        target_ingredients |>
          dplyr::select(ancestor_concept_id = ingredient_concept_id), # [FIXED]
        by = "ancestor_concept_id"
      ) |>
      dplyr::group_by(descendant_concept_id) |> # [FIXED]
      dplyr::summarise(n_specified = dplyr::n(), .groups = "drop") # [FIXED]

    specified_only_ids <- n_total_ingredients |>
      dplyr::inner_join(n_specified_ingredients, by = "descendant_concept_id") |> # [FIXED]
      dplyr::filter(n_total == n_specified) |> # [FIXED]
      dplyr::select(concept_id = descendant_concept_id) # [FIXED]

    result <- rxnorm_ext_candidates |>
      dplyr::semi_join(specified_only_ids, by = "concept_id") # [FIXED]
  }

  # De-duplicate and return lazy table
  result |>
    dplyr::distinct(concept_id, concept_name, concept_class_id, vocabulary_id) # [FIXED]
}
  )"
)

############################################################################################
## Write the Description file with dependencies
writeLines(
  con = file.path(pkg_path, "DESCRIPTION"),
  text = '
Package: myomoptools
Title: Utility Function Tools for Querying OMOP CDM Using Duckdb and dplyr
Version: 0.0.0.9000
Authors@R:
    person("Mike", "Seaborne", , "m.j.seaborne@swansea.ac.uk",
    role = c("aut", "cre"))
Description: Contains a collection of tools which utilise dplyr to query duckdb databases containing OMOP CDM metadata and vocabulary from Athena. The functions are used to simplify common queries.
Imports: DBI,
         dplyr,
         stringr,
         dbplyr
License: MIT + file LICENSE
Encoding: UTF-8
Roxygen: list(markdown = TRUE)
RoxygenNote: 7.3.3
'
)
############################################################################################
roxygen2::roxygenise(pkg_path)
r_binary_path <- file.path(R.home("bin"), "R")
system2(r_binary_path, c("CMD", "INSTALL", shQuote(pkg_path)))

rm(pkg_path, r_binary_path) # [FIXED] added missing closing parenthesis
############################################################################################