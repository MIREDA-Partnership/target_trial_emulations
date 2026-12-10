################################################################################
##               Local package for OMOP functions (DuckDB)                    ##
################################################################################
required_packages <- c(
  "usethis", "devtools", "roxygen2", "dplyr", "stringr",
  "dbplyr", "DBI", "duckdb"
)

packages_to_install <- setdiff(required_packages, installed.packages()[, "Package"])
if (length(packages_to_install) > 0) {
  install.packages(packages_to_install)
}

invisible(lapply(c("usethis", "devtools", "roxygen2"), library, character.only = TRUE))

# Select directory for the package
if (interactive() && .Platform$OS.type == "windows") {
  user_input <- utils::choose.dir(
    default = getwd(),
    caption = "Select the directory where you wish to save the package"
  )
  if (is.na(user_input) || !nzchar(user_input)) {
    user_input <- getwd()
    message("Selection cancelled. Falling back to working directory: ", user_input)
  }
} else {
  user_input <- getwd()
}

base_path <- gsub("\\\\", "/", gsub("^[\"']|[\"']$", "", trimws(user_input)))
pkg_path  <- file.path(base_path, "myomoptools")

# Initialise proper R package structure
usethis::create_package(pkg_path, open = FALSE, check_name = FALSE)

################################################################################
## Write DESCRIPTION (explicit Imports, no meta-package 'tidyverse')
################################################################################
writeLines(
  con = file.path(pkg_path, "DESCRIPTION"),
  text = r"-[Package: myomoptools
Title: Utility Function Tools For Querying OMOP CDM Using dplyr
Version: 0.0.0.9001
Authors@R: person("Mike", "Seaborne", , "m.j.seaborne@swansea.ac.uk", role = c("aut", "cre"))
Description: Utility functions using dplyr and dbplyr to query an OMOP CDM
    vocabulary and clinical tables in DuckDB.
Imports:
    DBI,
    dbplyr,
    dplyr,
    duckdb,
    stringr
License: MIT + file LICENSE
Encoding: UTF-8
Roxygen: list(markdown = TRUE)
RoxygenNote: 7.3.3
]-"
)

writeLines(
  con = file.path(pkg_path, "LICENSE"),
  text = paste0("YEAR: ", format(Sys.Date(), "%Y"), "\nCOPYRIGHT HOLDER: Mike Seaborne\n")
)

################################################################################
##                        Start creating functions                            ##
################################################################################

# -----------------------------------------------------------------------------
# A. Keyword search -- find concepts matching a term
# -----------------------------------------------------------------------------
writeLines(
  con  = file.path(pkg_path, "R/find_concepts.R"),
  text = r"-[
#' Search concepts by keywords
#'
#' Look for concepts within the OMOP CDM using keyword searches within
#' `concept_name`.
#'
#' @param cdm A list or CDM reference exposing `concept` as a lazy `tbl`.
#' @param keyword Search string or regular expression matched case-insensitively.
#' @param domain Optional OMOP `domain_id` filter (e.g. `"Condition"`).
#' @param vocab_id Optional OMOP `vocabulary_id` filter (e.g. `"SNOMED"`, `"RxNorm"`).
#' @param standard_only Logical; if `TRUE` (default), keep only `standard_concept == "S"`.
#' @param fixed Logical; if `TRUE` (default), match `keyword` as a literal substring
#'   rather than a regular expression.
#' @param collect Logical; if `TRUE`, materialise and return a tibble. If `FALSE`
#'   (default), return a lazy `tbl`.
#'
#' @return A lazy `tbl` or tibble of matching concepts.
#' @importFrom dplyr collect filter select
#' @importFrom stringr fixed str_detect
#' @export
find_concepts <- function(cdm,
                          keyword,
                          domain        = NULL,
                          vocab_id      = NULL,
                          standard_only = TRUE,
                          fixed         = TRUE,
                          collect       = FALSE) {
  stopifnot(
    !is.null(cdm$concept),
    length(keyword) == 1L,
    nzchar(keyword),
    is.logical(standard_only), length(standard_only) == 1L,
    is.logical(fixed), length(fixed) == 1L,
    is.logical(collect), length(collect) == 1L
  )

  pattern <- if (isTRUE(fixed)) {
    stringr::fixed(tolower(keyword))
  } else {
    tolower(keyword)
  }

  q <- cdm$concept |>
    dplyr::filter(stringr::str_detect(tolower(concept_name), .env$pattern))

  if (isTRUE(standard_only)) {
    q <- q |> dplyr::filter(standard_concept == "S")
  }
  if (!is.null(domain)) {
    q <- q |> dplyr::filter(domain_id %in% .env$domain)
  }
  if (!is.null(vocab_id)) {
    q <- q |> dplyr::filter(vocabulary_id %in% .env$vocab_id)
  }

  q <- q |>
    dplyr::select(
      concept_id, concept_name, domain_id, vocabulary_id,
      concept_class_id, concept_code, standard_concept, valid_end_date
    )

  if (isTRUE(collect)) dplyr::collect(q) else q
}
]-"
)

# -----------------------------------------------------------------------------
# B. Descendant concepts -- all children/grandchildren via CONCEPT_ANCESTOR
# -----------------------------------------------------------------------------
writeLines(
  con  = file.path(pkg_path, "R/get_descendants.R"),
  text = r"-[
#' Find descendants of one or more concept_ids
#'
#' Traverse `concept_ancestor` downward from `root_concept_id` to find
#' descendant concepts.
#'
#' @param cdm A list or CDM reference exposing `concept` and `concept_ancestor`.
#' @param root_concept_id Vector of ancestor `concept_id`(s).
#' @param min_sep Minimum level of descendant separation (default `1L`; use `0L` to include self).
#' @param max_sep Optional maximum level of descendant separation (`NULL` for all).
#' @param domain Optional `domain_id` filter (e.g. `"Condition"`).
#' @param standard_only Logical; if `TRUE` (default), restrict to standard valid concepts.
#' @param collect Logical; if `TRUE`, materialise and return a tibble ordered by
#'   separation and name. If `FALSE` (default), return a lazy `tbl`.
#'
#' @return A lazy `tbl` or tibble of descendant concepts.
#' @importFrom dplyr arrange collect filter inner_join select
#' @export
get_descendants <- function(cdm,
                            root_concept_id,
                            min_sep       = 1L,
                            max_sep       = NULL,
                            domain        = NULL,
                            standard_only = TRUE,
                            collect       = FALSE) {
  stopifnot(
    !is.null(cdm$concept_ancestor),
    !is.null(cdm$concept),
    length(root_concept_id) > 0L,
    is.logical(standard_only), length(standard_only) == 1L,
    is.logical(collect), length(collect) == 1L
  )

  q <- cdm$concept_ancestor |>
    dplyr::filter(
      ancestor_concept_id %in% .env$root_concept_id,
      min_levels_of_separation >= .env$min_sep
    )

  if (!is.null(max_sep)) {
    q <- q |> dplyr::filter(min_levels_of_separation <= .env$max_sep)
  }

  c_tbl <- cdm$concept
  if (isTRUE(standard_only)) {
    c_tbl <- c_tbl |>
      dplyr::filter(standard_concept == "S", is.na(invalid_reason) | invalid_reason == "")
  }
  if (!is.null(domain)) {
    c_tbl <- c_tbl |> dplyr::filter(domain_id %in% .env$domain)
  }

  q <- q |>
    dplyr::inner_join(
      c_tbl |> dplyr::select(concept_id, concept_name, domain_id, vocabulary_id, concept_code),
      by = c("descendant_concept_id" = "concept_id")
    ) |>
    dplyr::select(
      descendant_concept_id, concept_name, domain_id, vocabulary_id,
      concept_code, min_levels_of_separation, max_levels_of_separation
    )

  if (isTRUE(collect)) {
    q |>
      dplyr::arrange(min_levels_of_separation, concept_name) |>
      dplyr::collect()
  } else {
    q
  }
}
]-"
)

# -----------------------------------------------------------------------------
# C. Ancestor concepts -- walk UP the hierarchy
# -----------------------------------------------------------------------------
writeLines(
  con  = file.path(pkg_path, "R/get_ancestors.R"),
  text = r"-[
#' Find ancestors of one or more leaf concept_ids
#'
#' Traverse `concept_ancestor` upward from `leaf_concept_id`.
#'
#' @param cdm A list or CDM reference exposing `concept` and `concept_ancestor`.
#' @param leaf_concept_id Vector of descendant `concept_id`(s).
#' @param max_sep Optional maximum degrees of separation (`NULL` for all).
#' @param standard_only Logical; if `TRUE` (default), restrict to standard valid concepts.
#' @param collect Logical; if `TRUE`, materialise and return a tibble ordered by
#'   separation and name. If `FALSE` (default), return a lazy `tbl`.
#'
#' @return A lazy `tbl` or tibble of ancestor concepts.
#' @importFrom dplyr arrange collect filter inner_join select
#' @export
get_ancestors <- function(cdm,
                          leaf_concept_id,
                          max_sep       = NULL,
                          standard_only = TRUE,
                          collect       = FALSE) {
  stopifnot(
    !is.null(cdm$concept_ancestor),
    !is.null(cdm$concept),
    length(leaf_concept_id) > 0L,
    is.logical(standard_only), length(standard_only) == 1L,
    is.logical(collect), length(collect) == 1L
  )

  q <- cdm$concept_ancestor |>
    dplyr::filter(
      descendant_concept_id %in% .env$leaf_concept_id,
      min_levels_of_separation >= 1L
    )

  if (!is.null(max_sep)) {
    q <- q |> dplyr::filter(min_levels_of_separation <= .env$max_sep)
  }

  c_tbl <- cdm$concept
  if (isTRUE(standard_only)) {
    c_tbl <- c_tbl |>
      dplyr::filter(standard_concept == "S", is.na(invalid_reason) | invalid_reason == "")
  }

  q <- q |>
    dplyr::inner_join(
      c_tbl |> dplyr::select(concept_id, concept_name, domain_id, vocabulary_id, concept_code),
      by = c("ancestor_concept_id" = "concept_id")
    ) |>
    dplyr::select(
      ancestor_concept_id, concept_name, domain_id, vocabulary_id,
      concept_code, min_levels_of_separation
    )

  if (isTRUE(collect)) {
    q |>
      dplyr::arrange(min_levels_of_separation, concept_name) |>
      dplyr::collect()
  } else {
    q
  }
}
]-"
)

# -----------------------------------------------------------------------------
# D. Source code -> standard OMOP mapping
# -----------------------------------------------------------------------------
writeLines(
  con  = file.path(pkg_path, "R/map_source_to_standard.R"),
  text = r"-[
#' Map source vocabulary codes to standard OMOP concepts
#'
#' @param cdm A list or CDM reference exposing `concept` and `concept_relationship`.
#' @param source_vocab_id Source `vocabulary_id` (e.g. `"Read"`, `"ICD10"`, `"OPCS4"`).
#' @param keyword Optional keyword matched case-insensitively against `concept_name`.
#' @param source_code Optional vector of source `concept_code`(s).
#' @param fixed Logical; if `TRUE` (default), match `keyword` as a literal substring
#'   rather than a regular expression.
#' @param collect Logical; if `TRUE`, materialise and return a tibble. If `FALSE`
#'   (default), return a lazy `tbl`.
#'
#' @return A lazy `tbl` or tibble of mapped source-to-standard concept pairs.
#' @importFrom dplyr collect filter inner_join select
#' @importFrom stringr fixed str_detect
#' @export
map_source_to_standard <- function(cdm,
                                   source_vocab_id,
                                   keyword     = NULL,
                                   source_code = NULL,
                                   fixed       = TRUE,
                                   collect     = FALSE) {
  stopifnot(
    !is.null(cdm$concept),
    !is.null(cdm$concept_relationship),
    length(source_vocab_id) == 1L,
    is.logical(fixed), length(fixed) == 1L,
    is.logical(collect), length(collect) == 1L
  )

  src <- cdm$concept |>
    dplyr::filter(vocabulary_id == .env$source_vocab_id)

  if (!is.null(keyword)) {
    stopifnot(length(keyword) == 1L, nzchar(keyword))
    pattern <- if (isTRUE(fixed)) {
      stringr::fixed(tolower(keyword))
    } else {
      tolower(keyword)
    }
    src <- src |>
      dplyr::filter(stringr::str_detect(tolower(concept_name), .env$pattern))
  }
  if (!is.null(source_code)) {
    src <- src |>
      dplyr::filter(concept_code %in% .env$source_code)
  }

  q <- src |>
    dplyr::inner_join(
      cdm$concept_relationship |>
        dplyr::filter(relationship_id == "Maps to", is.na(invalid_reason) | invalid_reason == ""),
      by = c("concept_id" = "concept_id_1")
    ) |>
    dplyr::inner_join(
      cdm$concept |>
        dplyr::filter(standard_concept == "S", is.na(invalid_reason) | invalid_reason == "") |>
        dplyr::select(
          standard_concept_id   = concept_id,
          standard_concept_name = concept_name,
          standard_domain       = domain_id,
          standard_vocab        = vocabulary_id,
          standard_code         = concept_code
        ),
      by = c("concept_id_2" = "standard_concept_id")
    ) |>
    dplyr::select(
      source_concept_id   = concept_id,
      source_concept_name = concept_name,
      source_code         = concept_code,
      standard_concept_id = concept_id_2,
      standard_concept_name,
      standard_domain,
      standard_vocab,
      standard_code
    )

  if (isTRUE(collect)) dplyr::collect(q) else q
}
]-"
)

# -----------------------------------------------------------------------------
# E. Reverse lookup -- standard concept -> source codes mapping to it
# -----------------------------------------------------------------------------
writeLines(
  con  = file.path(pkg_path, "R/get_source_codes.R"),
  text = r"-[
#' Retrieve source codes that map to standard OMOP concept_ids
#'
#' @param cdm A list or CDM reference exposing `concept` and `concept_relationship`.
#' @param standard_concept_id Vector of standard `concept_id`(s).
#' @param source_vocab_id Optional source `vocabulary_id` filter (e.g. `"ICD10"`, `"Read"`).
#' @param collect Logical; if `TRUE`, materialise and return a tibble ordered by
#'   source vocabulary and code. If `FALSE` (default), return a lazy `tbl`.
#'
#' @return A lazy `tbl` or tibble of source codes mapping into `standard_concept_id`.
#' @importFrom dplyr arrange collect filter inner_join select
#' @export
get_source_codes <- function(cdm,
                             standard_concept_id,
                             source_vocab_id = NULL,
                             collect         = FALSE) {
  stopifnot(
    !is.null(cdm$concept),
    !is.null(cdm$concept_relationship),
    length(standard_concept_id) > 0L,
    is.logical(collect), length(collect) == 1L
  )

  q <- cdm$concept_relationship |>
    dplyr::filter(
      concept_id_2 %in% .env$standard_concept_id,
      relationship_id == "Maps to",
      is.na(invalid_reason) | invalid_reason == ""
    ) |>
    dplyr::inner_join(
      cdm$concept |> dplyr::select(concept_id, concept_name, vocabulary_id, concept_code),
      by = c("concept_id_1" = "concept_id")
    )

  if (!is.null(source_vocab_id)) {
    q <- q |> dplyr::filter(vocabulary_id %in% .env$source_vocab_id)
  }

  q <- q |>
    dplyr::select(
      source_concept_id   = concept_id_1,
      source_concept_name = concept_name,
      source_vocab        = vocabulary_id,
      source_code         = concept_code
    )

  if (isTRUE(collect)) {
    q |>
      dplyr::arrange(source_vocab, source_code) |>
      dplyr::collect()
  } else {
    q
  }
}
]-"
)

# -----------------------------------------------------------------------------
# F. Concept synonyms -- alternative names for a concept
# -----------------------------------------------------------------------------
writeLines(
  con  = file.path(pkg_path, "R/get_synonyms.R"),
  text = r"-[
#' Retrieve synonyms for one or more concept_ids
#'
#' @param cdm A list or CDM reference exposing `concept` and `concept_synonym`.
#' @param concept_ids Vector of `concept_id`(s).
#' @param collect Logical; if `TRUE`, materialise and return a tibble ordered by
#'   `concept_id` and `concept_synonym_name`. If `FALSE` (default), return a lazy `tbl`.
#'
#' @return A lazy `tbl` or tibble of concept synonyms.
#' @importFrom dplyr arrange collect filter inner_join select
#' @export
get_synonyms <- function(cdm, concept_ids, collect = FALSE) {
  stopifnot(
    !is.null(cdm$concept),
    !is.null(cdm$concept_synonym),
    length(concept_ids) > 0L,
    is.logical(collect), length(collect) == 1L
  )

  q <- cdm$concept_synonym |>
    dplyr::filter(concept_id %in% .env$concept_ids) |>
    dplyr::inner_join(
      cdm$concept |> dplyr::select(concept_id, concept_name, vocabulary_id),
      by = "concept_id"
    ) |>
    dplyr::select(concept_id, concept_name, concept_synonym_name, language_concept_id)

  if (isTRUE(collect)) {
    q |>
      dplyr::arrange(concept_id, concept_synonym_name) |>
      dplyr::collect()
  } else {
    q
  }
}
]-"
)

# -----------------------------------------------------------------------------
# G. Drugs -- RxNorm / RxNorm Extension (dm+d) concepts for ingredients
# -----------------------------------------------------------------------------
writeLines(
  con  = file.path(pkg_path, "R/get_drugs_list.R"),
  text = r"-[
#' Retrieve RxNorm Extension (dm+d) drug concepts from an OMOP CDM
#'
#' @param cdm A list or CDM reference exposing `concept`, `concept_ancestor`,
#'   and `concept_relationship`.
#' @param ingredients Character vector of RxNorm ingredient names (case-insensitive).
#' @param dose_form_groups Character vector of RxNorm Dose Form Group names, or `"ALL"`.
#' @param combination One of `"single_only"`, `"any"`, or `"specified_only"`.
#' @param collect Logical; if `TRUE`, materialise and return a tibble ordered by
#'   `concept_class_id` and `concept_name`. If `FALSE` (default), return a lazy `tbl`.
#'
#' @return A lazy `tbl` or tibble of matching drug concepts.
#' @importFrom dplyr arrange collect distinct filter group_by inner_join n select semi_join summarise
#' @export
get_drugs_list <- function(cdm,
                           ingredients,
                           dose_form_groups = "ALL",
                           combination      = c("single_only", "any", "specified_only"),
                           collect          = FALSE) {
  stopifnot(
    !is.null(cdm$concept), !is.null(cdm$concept_ancestor), !is.null(cdm$concept_relationship),
    length(ingredients) > 0L, length(dose_form_groups) > 0L,
    is.logical(collect), length(collect) == 1L
  )

  combination <- match.arg(combination)
  ingredients_lc <- tolower(ingredients)
  dose_form_groups_lc <- if (!identical(dose_form_groups, "ALL")) tolower(dose_form_groups)

  target_ingredients <- cdm$concept |>
    dplyr::filter(
      tolower(concept_name) %in% .env$ingredients_lc,
      vocabulary_id    == "RxNorm",
      concept_class_id == "Ingredient",
      standard_concept == "S",
      is.na(invalid_reason) | invalid_reason == ""
    ) |>
    dplyr::select(ingredient_concept_id = concept_id, ingredient_name = concept_name)

  rxnorm_descendants <- cdm$concept_ancestor |>
    dplyr::inner_join(target_ingredients, by = c("ancestor_concept_id" = "ingredient_concept_id")) |>
    dplyr::inner_join(
      cdm$concept |>
        dplyr::filter(vocabulary_id == "RxNorm", is.na(invalid_reason) | invalid_reason == "") |>
        dplyr::select(concept_id),
      by = c("descendant_concept_id" = "concept_id")
    ) |>
    dplyr::select(rxnorm_bridge_id = descendant_concept_id, ingredient_name)

  if (!identical(dose_form_groups, "ALL")) {
    dfg_descendants <- cdm$concept |>
      dplyr::filter(
        tolower(concept_name) %in% .env$dose_form_groups_lc,
        concept_class_id == "Dose Form Group",
        vocabulary_id    == "RxNorm"
      ) |>
      dplyr::select(ancestor_concept_id = concept_id) |>
      dplyr::inner_join(
        cdm$concept_ancestor |> dplyr::select(ancestor_concept_id, descendant_concept_id),
        by = "ancestor_concept_id"
      ) |>
      dplyr::select(dfg_concept_id = descendant_concept_id)

    rxnorm_bridge <- rxnorm_descendants |>
      dplyr::inner_join(
        cdm$concept_relationship |>
          dplyr::filter(relationship_id == "Has dose form group", is.na(invalid_reason) | invalid_reason == "") |>
          dplyr::inner_join(dfg_descendants, by = c("concept_id_2" = "dfg_concept_id")) |>
          dplyr::select(concept_id_1),
        by = c("rxnorm_bridge_id" = "concept_id_1")
      ) |>
      dplyr::distinct()
  } else {
    rxnorm_bridge <- rxnorm_descendants |> dplyr::distinct()
  }

  rxnorm_ext_candidates <- cdm$concept_ancestor |>
    dplyr::inner_join(rxnorm_bridge, by = c("ancestor_concept_id" = "rxnorm_bridge_id")) |>
    dplyr::inner_join(
      cdm$concept |>
        dplyr::filter(vocabulary_id == "RxNorm Extension", is.na(invalid_reason) | invalid_reason == "") |>
        dplyr::select(concept_id, concept_name, concept_class_id, vocabulary_id),
      by = c("descendant_concept_id" = "concept_id")
    ) |>
    dplyr::select(
      concept_id = descendant_concept_id, concept_name,
      concept_class_id, vocabulary_id, ingredient_name
    ) |>
    dplyr::distinct()

  rxnorm_std_ingredients <- cdm$concept |>
    dplyr::filter(
      vocabulary_id    == "RxNorm",
      concept_class_id == "Ingredient",
      standard_concept == "S"
    ) |>
    dplyr::select(ancestor_concept_id = concept_id)

  if (combination == "any") {
    result <- rxnorm_ext_candidates
  } else if (combination == "single_only") {
    mono_ids <- cdm$concept_ancestor |>
      dplyr::semi_join(rxnorm_ext_candidates, by = c("descendant_concept_id" = "concept_id")) |>
      dplyr::inner_join(rxnorm_std_ingredients, by = "ancestor_concept_id") |>
      dplyr::group_by(descendant_concept_id) |>
      dplyr::summarise(n_ingredients = dplyr::n(), .groups = "drop") |>
      dplyr::filter(n_ingredients == 1L) |>
      dplyr::select(concept_id = descendant_concept_id)

    result <- rxnorm_ext_candidates |>
      dplyr::semi_join(mono_ids, by = "concept_id")
  } else {
    n_total_ingredients <- cdm$concept_ancestor |>
      dplyr::semi_join(rxnorm_ext_candidates, by = c("descendant_concept_id" = "concept_id")) |>
      dplyr::inner_join(rxnorm_std_ingredients, by = "ancestor_concept_id") |>
      dplyr::group_by(descendant_concept_id) |>
      dplyr::summarise(n_total = dplyr::n(), .groups = "drop")

    n_specified_ingredients <- cdm$concept_ancestor |>
      dplyr::semi_join(rxnorm_ext_candidates, by = c("descendant_concept_id" = "concept_id")) |>
      dplyr::inner_join(
        target_ingredients |> dplyr::select(ancestor_concept_id = ingredient_concept_id),
        by = "ancestor_concept_id"
      ) |>
      dplyr::group_by(descendant_concept_id) |>
      dplyr::summarise(n_specified = dplyr::n(), .groups = "drop")

    specified_only_ids <- n_total_ingredients |>
      dplyr::inner_join(n_specified_ingredients, by = "descendant_concept_id") |>
      dplyr::filter(n_total == n_specified) |>
      dplyr::select(concept_id = descendant_concept_id)

    result <- rxnorm_ext_candidates |>
      dplyr::semi_join(specified_only_ids, by = "concept_id")
  }

  out <- result |>
    dplyr::distinct(concept_id, concept_name, concept_class_id, vocabulary_id)

  if (isTRUE(collect)) {
    out |>
      dplyr::arrange(concept_class_id, concept_name) |>
      dplyr::collect()
  } else {
    out
  }
}
]-"
)

################################################################################
## Document, Unload Stale Namespace, Install & Reload Package
################################################################################
roxygen2::roxygenise(pkg_path)

if ("package:myomoptools" %in% search()) {
  try(detach("package:myomoptools", unload = TRUE, character.only = TRUE), silent = TRUE)
}
if ("myomoptools" %in% loadedNamespaces()) {
  try(unloadNamespace("myomoptools"), silent = TRUE)
}

r_binary_path <- file.path(R.home("bin"), "R")
status <- system2(r_binary_path, c("CMD", "INSTALL", shQuote(pkg_path)))
if (!identical(status, 0L)) {
  stop("R CMD INSTALL failed with status ", status)
}
message("Successfully installed 'myomoptools' from ", pkg_path)

library(myomoptools)

rm(
  required_packages, packages_to_install, user_input, base_path,
  pkg_path, r_binary_path, status
)
gc()
