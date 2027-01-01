.custom_bayes_policy <- function(object) {
  is.null(.native_ordered_structure(object)) &&
    (.posterior_contract_structure(object) == "fringe" ||
       (object@demand_model == "logit" && object@supply_model == 5L))
}

#' Inspect and check a Bayesian policy before simulating draws
#'
#' @param object A fitted or directly specified BayesFit.
#' @param counterfactual A proposal created with [antitrust::counterfactual()].
#' @details Validation checks the proposal in each observed market and year
#' using the default simulation labels. Use a separate simulation for a
#' subset of markets or for replacement labels. No draws are extracted and
#' no equilibrium is solved. Validation checks explicit entrants, exits,
#' active labels, ownership, costs, quality and role requests. For product
#' combinations it tracks the replacement label and retired products.
#' The structural simulator resolves the replacement's demand and costs
#' and checks ownership transfers on each draw.
#'
#' Posterior roles, latent demand, convergence and realized margins still
#' need draw-level checks. Inspect [simulation_diagnostics()] after simulation.
#' @return `model_capabilities()` returns a table of operations,
#' status and reasons. [antitrust::validate_counterfactual()] invisibly
#' returns the proposal on success.
#' @name bayesian-policies
#' @aliases model_capabilities,BayesFit-method
#' @importFrom antitrust model_capabilities validate_counterfactual
#' @exportMethod model_capabilities
setMethod("model_capabilities", "BayesFit", function(object) {
  structure <- .native_ordered_structure(object)
  supported <- c("ownership", "costs", "exit", "path")
  conditional <- c(welfare = "Requires posterior draws with defined welfare.")
  unavailable <- character()
  if (!is.null(structure)) {
    role <- if (structure == "stackelberg") "leader" else "core"
    conditional[role] <- "Identify active firms after ownership and exit changes."
    conditional["quality"] <- "Name active products under the fitted role game."
    unavailable[c("entry", "combine")] <- "A role game keeps the original product lineup."
  } else {
    spec <- .bayes_model_spec(list(demand_model = object@demand_model,
                                   supply_model = object@supply_model))
    custom <- .custom_bayes_policy(object)
    if (custom) {
      unavailable[c("entry", "combine", "quality")] <-
        "The custom Bayesian margin equation has no product transformation."
    } else {
      row <- antitrust::supportedModels()[spec$id, ]
      if (row$entry) conditional["entry"] <- "Supply an entrant with all required conduct inputs."
      if (row$quality) conditional["quality"] <- "Name active products in every selected market."
      if (row$combine) conditional["combine"] <- "Use products under common post-step ownership."
    }
    if (spec$conduct == "bargaining") {
      conditional["bargaining"] <- if (custom) {
        "Repeat one common power in [0, 1) for every product."
      } else "Supply one bargaining power per product."
    }
  }
  antitrust::capability_table(supported, conditional, unavailable)
})

#' @rdname bayesian-policies
#' @exportMethod validate_counterfactual
setMethod("validate_counterfactual", "BayesFit", function(object, counterfactual) {
  if (!is(counterfactual, "Counterfactual")) stop("Supply a Counterfactual proposal.")
  validObject(counterfactual)
  capabilities <- model_capabilities(object)
  allowed <- setdiff(capabilities$operation[capabilities$status != "unavailable"],
                     c("path", "welfare"))
  for (step in counterfactual@steps) {
    unsupported <- setdiff(names(step@changes), allowed)
    if (length(unsupported)) stop("Unsupported Bayesian policy: ", paste(unsupported, collapse = ", "))
  }
  native <- !is.null(.native_ordered_structure(object))
  setup <- if (is(object, "BayesSpecifiedFit")) {
    .specified_simulation_units(object, NULL, NULL)
  } else .estimated_simulation_units(object, NULL, unique(object@data$year))
  for (info in setup$info) {
    data <- setup$data[info$idx, , drop = FALSE]
    labels <- .simulation_labels(object, data, native)
    tryCatch(.check_bayes_lineup(counterfactual, as.character(labels),
                                 as.character(data$group), native,
                                 .custom_bayes_policy(object)),
             error = function(e) stop("Market ", info$unit_id, ": ", conditionMessage(e), call. = FALSE))
  }
  invisible(counterfactual)
})

.bayes_ownership_matrix <- function(value, labels) {
  n <- length(labels)
  if (!is.numeric(value) || !identical(dim(value), c(n, n)) ||
      any(!is.finite(value) | value < 0) || any(colSums(unique(value)) > 1))
    stop("Invalid ownership matrix: supply a square matrix of nonnegative profit shares ",
         "whose distinct rows sum to at most one per product.")
  index <- function(keys) {
    if (is.null(keys)) return(seq_len(n))
    antitrust::align_market_vector(stats::setNames(seq_len(n), keys), labels, "ownership")
  }
  value[index(rownames(value)), index(colnames(value)), drop = FALSE]
}

.bayes_post_owners <- function(value, owners, labels, native) {
  if (is.matrix(value)) {
    if (native) stop("Role games require a firm-ID vector.")
    weights <- .bayes_ownership_matrix(value, labels)
    groups <- max.col(weights, ties.method = "first")
    if (!all(weights == outer(groups, groups, "=="))) return(rep(NA_character_, length(labels)))
    return(labels[groups])
  }
  if (!is.null(names(value)) && anyNA(owners))
    stop("Named ownership changes require full common ownership.")
  .simulation_owners(value, owners, labels)
}

# Track the observed lineup only. Structural combination prices, costs and
# demand weights remain draw-specific and are never imputed in preflight.
.bayes_combine <- function(x, labels, owners, active) {
  after <- .bayes_post_owners(x$ownership, owners, labels, FALSE)
  if (anyNA(owners) || anyNA(after)) stop("Combination requires full common ownership.")
  ids <- x$combine$products
  groups <- split(which(active), after[active])
  merged <- Filter(function(i) length(unique(owners[i])) > 1L, groups)
  if (is.null(ids)) {
    if (length(merged) != 1L || length(unique(owners[merged[[1L]]])) != 2L)
      stop("Select source products explicitly with combine = list(products = ...).")
    ids <- labels[active & owners %in% owners[merged[[1L]]]]
  }
  if (!is.character(ids) || length(ids) < 2L || anyDuplicated(ids) ||
      !all(ids %in% labels[active])) stop("Combination requires distinct active products.")
  selected <- which(labels %in% ids)
  if (length(unique(after[selected])) != 1L) {
    parties <- unique(owners[selected])
    matches <- Filter(function(i) setequal(owners[i], parties), merged)
    if (length(parties) != 2L || length(matches) != 1L)
      stop("Combined products must have a common owner.")
    after[selected] <- after[matches[[1L]][1L]]
  }
  label <- x$combine$label %||% paste(labels[selected], collapse = " + ")
  if (!is.character(label) || length(label) != 1L || is.na(label) || !nzchar(trimws(label)))
    stop("Use a single nonblank label for the combined product.")
  list(label = label, selected = selected, owners = after)
}

.check_bayes_lineup <- function(proposal, labels, owners, native, custom) {
  active <- rep(TRUE, length(labels))
  for (step in proposal@steps) {
    x <- step@changes
    for (field in c("ownership", "costs", "quality")) {
      if (any(names(x[[field]]) %in% labels[!active]))
        stop(field, " references an inactive product.")
    }
    added <- vapply(x$entry, methods::slot, character(1), "label")
    if (!is.null(x$combine)) {
      combined <- .bayes_combine(x, labels, owners, active)
      owners <- combined$owners
      active[combined$selected] <- FALSE
      added <- c(added, combined$label)
    }
    if (length(added)) {
      if (anyDuplicated(c(labels, added))) stop("Entrants need unique new labels.")
      labels <- c(labels, added)
      owners <- c(owners, make.unique(c(owners, added))[length(owners) + seq_along(added)])
      active <- c(active, rep(TRUE, length(added)))
    }
    n <- length(labels)
    if (is.null(x$combine)) {
      owners <- .bayes_post_owners(x$ownership, owners, labels, native)
    } else owners[n] <- owners[combined$selected[1L]]
    costs <- .stack_native_cost_delta(x$costs, labels, n)
    if (native && (length(proposal@steps) > 1L || !is.null(x$quality)) && any(costs <= -1))
      stop("Role path costs must be greater than -1.")
    active <- active & .stack_native_subset(x$exit, labels, n)
    if (!any(active)) stop("Retain at least one active product.")
    if (!is.null(x$quality)) {
      antitrust::align_market_vector(x$quality, labels[active], "quality", partial = TRUE)
      if (any(x$quality <= -1)) stop("Quality changes must exceed -1.")
    }
    if (!is.null(x$bargaining)) {
      b <- antitrust::align_market_vector(x$bargaining, labels, "bargaining")
      if (custom) .common_bargaining_power(b)
      if (!is.numeric(b) || any(!is.finite(b) | b < 0 | b > 1))
        stop("Invalid bargaining power.")
    }
    if (!is.null(x$leader) || !is.null(x$core)) {
      .native_role_ids(x$leader %||% x$core, owners, labels, active)
    }
  }
  invisible(NULL)
}
