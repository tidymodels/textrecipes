#' Indicator Variables via Feature Hashing
#'
#' `step_dummy_hash()` creates a *specification* of a recipe step that will
#' convert factors or character columns into a series of binary (or signed
#' binary) indicator columns.
#'
#' @template args-recipe
#' @template args-dots
#' @template args-role_predictors
#' @template args-trained
#' @template args-columns
#' @param signed A logical, indicating whether to use a signed hash-function
#'   (generating values of -1, 0, or 1), to reduce collisions when hashing.
#'   Defaults to `TRUE`.
#' @param num_terms An integer, the number of variables to output. Defaults to
#'   `32`.
#' @param collapse A logical. Should all of the selected columns be collapsed
#'   into a single column to create a single set of hashed features? Defaults
#'   to `FALSE`.
#' @template args-prefix
#' @template args-sparse
#' @template args-keep_original_cols
#' @template args-skip
#' @template args-id
#'
#' @template returns
#'
#' @details
#'
#' Feature hashing, or the hashing trick, is a transformation of a text variable
#' into a new set of numerical variables. This is done by applying a hashing
#' function over the values of the factor levels and using the hash values as
#' feature indices. This allows for a low memory representation of the data and
#' can be very helpful when a qualitative predictor has many levels or is
#' expected to have new levels during prediction. This implementation is done
#' using the MurmurHash3 method, with the same seeds and results as
#' [text2vec::hash_vectorizer()].
#'
#' The argument `num_terms` controls the number of indices that the hashing
#' function will map to. This is the tuning parameter for this transformation.
#' Since the hashing function can map two different tokens to the same index,
#' a higher value of `num_terms` will result in a lower chance of collision.
#'
#' The new columns will have names that begin with `prefix`, then the name of
#' the variable, then the index of the hash, all separated by `_`. The indices
#' are padded with zeros to the same width. For example, with the default
#' `prefix = "dummyhash"` and a variable named `text`, `num_terms = 12` gives
#' `dummyhash_text_01` to `dummyhash_text_12`. If `collapse = TRUE`, the
#' variable name is replaced by the names of all selected variables joined by
#' `_`, such as `dummyhash_text_g_01` when `text` and `g` are selected.
#'
#' @details
#'
#' # Tidying
#'
#' When you [`tidy()`][recipes::tidy.recipe()] this step, a tibble is returned with
#' columns `terms`, `value`, `num_terms`, `collapse`, and `id`:
#'
#' \describe{
#'   \item{terms}{character, the selectors or variables selected}
#'   \item{value}{logical, whether a signed hashing was performed}
#'   \item{num_terms}{integer, number of terms}
#'   \item{collapse}{logical, were the columns collapsed}
#'   \item{id}{character, id of this step}
#' }
#'
#' ```{r, echo = FALSE, results="asis"}
#' step <- "step_dummy_hash"
#' result <- knitr::knit_child("man/rmd/tunable-args.Rmd")
#' cat(result)
#' ```
#'
#' @template sparse-creation
#'
#' @template case-weights-not-supported
#'
#' @references Kilian Weinberger; Anirban Dasgupta; John Langford; Alex Smola;
#'   Josh Attenberg (2009).
#'
#'   Kuhn and Johnson (2019), Chapter 7,
#'   \url{https://feat.engineering/}
#'
#' @seealso [recipes::step_dummy()]
#' @family Steps for Numeric Variables From Characters
#'
#' @examplesIf all(c("modeldata") %in% rownames(installed.packages()))
#'
#' library(recipes)
#' library(modeldata)
#' data(grants)
#'
#' grants_rec <- recipe(~sponsor_code, data = grants_other) |>
#'   step_dummy_hash(sponsor_code)
#'
#' grants_obj <- grants_rec |>
#'   prep()
#'
#' bake(grants_obj, grants_test)
#'
#' tidy(grants_rec, number = 1)
#' tidy(grants_obj, number = 1)
#' @export
step_dummy_hash <-
  function(
    recipe,
    ...,
    role = "predictor",
    trained = FALSE,
    columns = NULL,
    signed = TRUE,
    num_terms = 32L,
    collapse = FALSE,
    prefix = "dummyhash",
    sparse = "auto",
    keep_original_cols = FALSE,
    skip = FALSE,
    id = rand_id("dummy_hash")
  ) {
    recipes::recipes_pkg_check(required_pkgs.step_dummy_hash())

    add_step(
      recipe,
      step_dummy_hash_new(
        terms = enquos(...),
        role = role,
        trained = trained,
        columns = columns,
        signed = signed,
        num_terms = num_terms,
        collapse = collapse,
        prefix = prefix,
        sparse = sparse,
        keep_original_cols = keep_original_cols,
        skip = skip,
        id = id
      )
    )
  }

step_dummy_hash_new <-
  function(
    terms,
    role,
    trained,
    columns,
    signed,
    collapse,
    num_terms,
    prefix,
    sparse,
    keep_original_cols,
    skip,
    id
  ) {
    step(
      subclass = "dummy_hash",
      terms = terms,
      role = role,
      trained = trained,
      columns = columns,
      signed = signed,
      num_terms = num_terms,
      collapse = collapse,
      prefix = prefix,
      sparse = sparse,
      keep_original_cols = keep_original_cols,
      skip = skip,
      id = id
    )
  }

#' @export
prep.step_dummy_hash <- function(x, training, info = NULL, ...) {
  col_names <- recipes_eval_select(x$terms, training, info)

  check_bool(x$signed, arg = "signed")
  check_number_whole(x$num_terms, min = 1, arg = "num_terms")
  check_bool(x$collapse, arg = "collapse")
  check_sparse_arg(x$sparse)

  check_type(training[, col_names], types = c("string", "factor", "ordered"))

  step_dummy_hash_new(
    terms = x$terms,
    role = x$role,
    trained = TRUE,
    columns = col_names,
    signed = x$signed,
    num_terms = x$num_terms,
    collapse = x$collapse,
    prefix = x$prefix,
    sparse = x$sparse,
    keep_original_cols = get_keep_original_cols(x),
    skip = x$skip,
    id = x$id
  )
}

# Splits each string on single spaces, keeping empty pieces, as
# text2vec::space_tokenizer() did. The appended space makes strsplit() keep a
# trailing empty piece and return "" for "" instead of character(0). Missing
# values give no tokens.
split_on_space <- function(x) {
  x <- enc2utf8(as.character(x))
  check_valid_utf8(x)
  if (length(x) == 0L) {
    return(list())
  }
  res <- strsplit(paste0(x, " "), " ", fixed = TRUE)
  res[is.na(x)] <- list(character())
  res
}

# Pastes the non-missing values together. A row where every value is missing
# stays missing, so it gives no tokens, as with `collapse = FALSE`.
collapse_values <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) {
    return(NA_character_)
  }
  paste0(x, collapse = "")
}

check_valid_utf8 <- function(x) {
  x <- enc2utf8(as.character(x))
  if (!all(validUTF8(x) | is.na(x))) {
    cli::cli_abort("Input contains strings with invalid UTF-8 encoding.")
  }
  invisible(x)
}

#' @export
bake.step_dummy_hash <- function(object, new_data, ...) {
  if (length(object$columns) == 0L) {
    # Empty selection
    return(new_data)
  }

  col_names <- object$columns
  hash_cols <- col_names
  hash_cols <- unname(hash_cols)

  check_new_data(col_names, object, new_data)

  collapse_col <- NULL
  if (object$collapse) {
    new_name <- paste0(col_names, collapse = "_")
    new_data <-
      new_data |>
      dplyr::rowwise() |>
      dplyr::mutate(
        !!new_name := collapse_values(
          dplyr::c_across(dplyr::all_of(hash_cols))
        )
      ) |>
      dplyr::ungroup()
    hash_cols <- new_name
    collapse_col <- new_name
  }

  for (hash_col in hash_cols) {
    tf_text <-
      hashing_function(
        split_on_space(as.character(new_data[[hash_col]])),
        paste0(
          object$prefix,
          "_",
          hash_col,
          "_",
          names0(object$num_terms, "")
        ),
        object$signed,
        object$num_terms,
        object$sparse
      )

    if (sparse_is_yes(object$sparse)) {
      tf_text <- purrr::map_dfc(tf_text, sparsevctrs::as_sparse_integer)
    } else {
      tf_text <- purrr::map_dfc(tf_text, as.integer)
    }

    tf_text <- recipes::check_name(tf_text, new_data, object, names(tf_text))

    new_data <- vec_cbind(new_data, tf_text)
  }

  new_data <- remove_original_cols(new_data, object, col_names)

  if (!is.null(collapse_col)) {
    new_data <- new_data[, !(colnames(new_data) %in% collapse_col), drop = FALSE]
  }

  new_data
}

#' @export
print.step_dummy_hash <-
  function(x, width = max(20, options()$width - 30), ...) {
    title <- "Feature hashing with "
    print_step(x$columns, x$terms, x$trained, title, width)
    invisible(x)
  }

#' @rdname step_dummy_hash
#' @usage NULL
#' @export
tidy.step_dummy_hash <- function(x, ...) {
  if (is_trained(x)) {
    res <- tibble(
      terms = unname(x$columns),
      value = x$signed,
      num_terms = x$num_terms,
      collapse = x$collapse
    )
  } else {
    term_names <- sel2char(x$terms)
    res <- tibble(
      terms = term_names,
      value = na_lgl,
      num_terms = na_int,
      collapse = na_lgl
    )
  }
  res$id <- x$id
  res
}

#' @rdname required_pkgs.step
#' @keywords internal
#' @export
required_pkgs.step_dummy_hash <- function(x, ...) {
  c("textrecipes")
}

#' @rdname tunable_textrecipes
#' @export
tunable.step_dummy_hash <- function(x, ...) {
  tibble::tibble(
    name = c("signed", "num_terms"),
    call_info = list(
      list(pkg = "dials", fun = "signed_hash"),
      list(pkg = "dials", fun = "num_hash", range = c(8, 12))
    ),
    source = "recipe",
    component = "step_dummy_hash",
    component_id = x$id
  )
}

#' @export
.recipes_estimate_sparsity.step_dummy_hash <- function(x, data, ...) {
  n_levels <- lapply(data, function(tmp) x$num_terms)

  lapply(n_levels, function(n_lvl) {
    c(
      n_cols = n_lvl,
      sparsity = 1 - 1 / n_lvl
    )
  })
}
