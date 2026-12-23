#' Create a `compphysiol_dosing` object
#'
#' Represents a dosing event for a `compphysiol_compartment_model`. A dose can be specified either as a bolus (instantaneous input)
#' or as an infusion (continuous input over time).
#'
#' ## Bolus
#' Provide `cmt`, `time`, and `amount`.
#' ## Infusion
#' In addition to `cmt` and `time`, provide any two of `amount`, `rate`, and `duration`. 
#' The missing quantity is derived automatically:
#' \deqn{amount = rate * duration}
#' \deqn{rate = amount / duration}
#' \deqn{duration = amount / rate}
#' The `rate` and `duration` argument must be specified as named arguments, not positional, to avoid any ambiguity.
#'
#' @param time compphysiol_dosing time(s) (numeric scalar or vector)
#' @param amount Amount(s) of dose (non-negative numeric scalar or vector, optional)
#' @param time_unit Optional unit for time (character scalar, e.g., "h", or `NULL`, the default)
#' @param amount_unit Optional unit for amount (character scalar, e.g., "mg", or `NULL`, the default)
#' @param molec The name of the molecule to be dosed (character scalar). 
#'   If only a single molecule is present in the model, this can be omitted.
#' @param cmt Compartment name (character scalar). If only a single compartment is present in the model, 
#'   this can be omitted.
#' @param ... For `dosing()`, unused: it enforces `rate` and `duration` for
#'   infusion dosing to be specified as named arguments only, not positional. For
#'   `c()`, `compphysiol_dosing` objects to combine; unused by the other methods.
#' @param rate Infusion rate (non-negative numeric scalar or vector, optional)
#' @param duration Infusion duration (positive numeric scalar or vector, optional)
#' @param x For methods, a `compphysiol_dosing` object.
#' @param i For subsetting methods, indices or names of the dosing events.
#' @param dose For `is_bolus()` and `is_infusion()`, a `compphysiol_dosing` object.
#' @return A `compphysiol_dosing` object
#' @examples
#' # Bolus of 100 at t=0
#' dosing(time = 0, amount = 100, cmt = "Central")
#' # Infusion examples (all equivalent)
#' dosing(time = 0, rate = 10, duration = 5, cmt = "Central")
#' dosing(time = 0, amount = 50, duration = 5, cmt = "Central")
#' dosing(time = 0, amount = 50, rate = 10, cmt = "Central")
#' # Vectorized dosing examples
#' dosing(time = c(0, 24, 48), amount = 100, cmt = "Central")
#' dosing(time = c(0, 24), amount = c(50, 60), rate = 10, cmt = "Central")
#'
#' # Identify boluses and infusions in a combined schedule
#' doses <- c(
#'     dosing(time = 0, amount = 100, cmt = "Central"),
#'     dosing(time = 12, amount = 100, duration = 1, cmt = "Central")
#' )
#' is_bolus(doses)
#' is_infusion(doses)
#' @seealso [modify_dosing] for adding dosing to models or adding and replacing
#'   dosing in experiments.
#' @export
dosing <- function(
    time = numeric(0),
    amount = NULL,
    time_unit = NULL,
    amount_unit = NULL,
    molec = NULL,
    cmt = NULL,
    ...,
    rate = NULL,
    duration = NULL
) {
    # Process NSE arguments for time, amount, rate, and duration, which might include units via `value[unit]`
    time <- .process_nse_arg(expr = substitute(time), envir = parent.frame(n = 1))
    amount <- .process_nse_arg(expr = substitute(amount), envir = parent.frame(n = 1))
    rate <- .process_nse_arg(expr = substitute(rate), envir = parent.frame(n = 1))
    duration <- .process_nse_arg(expr = substitute(duration), envir = parent.frame(n = 1))

    # Set units if specified via time_unit and amount_unit arguments
    if (!is.null(time_unit)) time <- units::set_units(time, time_unit, mode = "standard")
    if (!is.null(amount_unit)) amount <- units::set_units(amount, amount_unit, mode = "standard")

    # Early return for empty dosing
    ndose <- length(time)
    if (ndose == 0) {
        return(.new_dosing(
            .dosing_data_frame(
                time = numeric(0),
                amount = numeric(0),
                rate = numeric(0),
                duration = numeric(0),
                molec = character(0),
                cmt = character(0)
            )
        ))
    }

    # Validate inputs (using sign to support variables with/without units)
    stopifnot(is.numeric(time))
    if (!is.null(amount)) stopifnot(.dosing_is_numeric_input(amount))
    if (!is.null(rate)) stopifnot(.dosing_is_numeric_input(rate))
    if (!is.null(duration)) stopifnot(is.numeric(duration), sign(duration) == 1)

    # More strict checks on argument lengths than data.frame recycling rules, to avoid silent bugs from unintended recycling.
    stopifnot(
        "amount must be NULL, scalar or match length of time" = length(amount) %in% c(0, 1, ndose),
        "rate must be NULL, scalar or match length of time" = length(rate) %in% c(0, 1, ndose),
        "duration must be NULL, scalar or match length of time" = length(duration) %in% c(0, 1, ndose),
        "molec must be NULL, scalar or match length of time" = length(molec) %in% c(0, 1, ndose),
        "cmt must be NULL, scalar or match length of time" = length(cmt) %in% c(0, 1, ndose)
    )

    # Variables with units are not automatically recycled by data.frame -> do it here
    if (!is.null(amount)) amount <- rep(amount, length.out = ndose)
    if (!is.null(rate)) rate <- rep(rate, length.out = ndose)
    if (!is.null(duration)) duration <- rep(duration, length.out = ndose)

    # Uniformize molec and cmt to NA if NULL, to avoid issues with data.frame handling of NULL vs NA
    molec <- molec %||% NA_character_
    cmt <- cmt %||% NA_character_

    # Case 1: bolus dosing -- early return
    if (!is.null(amount) && is.null(rate) && is.null(duration)) {
        return(.new_dosing(
            .dosing_data_frame(
                time = time,
                amount = amount,
                rate = rep(NA_real_, ndose),
                duration = rep(NA_real_, ndose),
                molec = molec,
                cmt = cmt
            )
        ))
    }

    # Case 2: infusion dosing (need exactly two out of amount, rate, duration)
    nset <- sum(!sapply(list(amount, rate, duration), is.null))
    if (nset > 2) stop("Only two of amount, rate, and duration can be specified.")
    if (nset < 2) stop("Incomplete set of dosing arguments.")

    if (is.null(amount)) {
        amount <- rate * duration
    } else if (is.null(rate)) {
        rate <- amount / duration
    } else if (is.null(duration)) {
        duration <- amount / rate
    }

    .new_dosing(
        .dosing_data_frame(
            time = time,
            amount = amount,
            rate = rate,
            duration = duration,
            molec = molec,
            cmt = cmt
        )
    )
}

.new_dosing <- function(x) {
    structure(x, class = .compphysiol_class("compphysiol_dosing"))
}

.dosing_data_frame <- function(time, amount, rate, duration, molec, cmt) {
    data.frame(
        time = time,
        amount = I(.dosing_list_col(amount)),
        rate = I(.dosing_list_col(rate)),
        duration = duration,
        molec = molec,
        cmt = cmt
    )
}

.dosing_is_numeric_input <- function(x) {
    is.numeric(x) || (is.list(x) && all(vapply(x, is.numeric, logical(1))))
}

.dosing_list_col <- function(x) {
    lapply(seq_along(x), function(i) x[[i]])
}

.dosing_format_col <- function(x) {
    vapply(x, format, character(1))
}

.dosing_is_na_col <- function(x) {
    vapply(x, function(value) all(is.na(value)), logical(1))
}

#' Modify dosing
#'
#' `add_dosing()` adds bolus or infusion events to a compartment model or
#' appends them to every experiment in a collection. `replace_dosing()` replaces
#' the complete dosing schedule of a model or every experiment. A dosing
#' callback receives the current schedule and returns events to add or a
#' complete replacement, according to the verb.
#'
#' Dosing-set collections follow the same broadcasting and identifier alignment
#' rules as [parameter_sets()]: either collection may be scalar; otherwise
#' lengths and effective identifiers must match. Wholly unnamed collections
#' align by position. Scalar names do not constrain alignment.
#'
#' Infusion dosing on compartment models requires structural changes during
#' model preparation. If a model already contains infusion auxiliaries created
#' from an earlier dosing schedule,
#' `replace_dosing()` warns that it replaces the dosing component without
#' removing or rebuilding those auxiliary compartments, molecules, or
#' transports.
#'
#' @param object A `compphysiol_compartment_model` or
#'   `compphysiol_experiments` object.
#' @inheritParams dosing
#' @param dose A [dosing()] object, a [dosing_sets()] collection for experiments,
#'   or callback returning one dosing object. Constructed from
#'   the other inputs if omitted.
#' @returns The modified object.
#' @examples
#' model <- compartment_model() |>
#'     add_dosing(time = 0, amount = 100, duration = 5, cmt = "cen")
#' @seealso [dosing()] for construction; [modify_compartment_model] and
#'   [modify_experiments] for other modifiable components.
#' @name modify_dosing
#' @export
add_dosing <- function(
    object,
    dose,
    ...,
    time = numeric(0),
    amount = NULL,
    time_unit = NULL,
    amount_unit = NULL,
    molec = NULL,
    cmt = NULL,
    rate = NULL,
    duration = NULL
) {
    UseMethod("add_dosing")
}

#' @rdname modify_dosing
#' @export
add_dosing.compphysiol_compartment_model <- function(
    object, dose, ..., time = numeric(0), amount = NULL, time_unit = NULL,
    amount_unit = NULL, molec = NULL, cmt = NULL, rate = NULL, duration = NULL
) {
    model <- object

    call <- match.call()

    dose <- .forward_or_use(
        object_arg_name = "dose",
        constructor_name = "dosing",
        call = call,
        parent_env = parent.frame()
    )

    if (is.function(dose)) dose <- dose(model$doses)
    .check_class(dose, "compphysiol_dosing")

    model$doses <- c(model$doses, dose)
    model
}

#' @rdname modify_dosing
#' @export
replace_dosing.compphysiol_compartment_model <- function(
    object, dose, ..., time = numeric(0), amount = NULL, time_unit = NULL,
    amount_unit = NULL, molec = NULL, cmt = NULL, rate = NULL, duration = NULL
) {
    model <- object
    dose <- .forward_or_use(
        object_arg_name = "dose",
        constructor_name = "dosing",
        call = match.call(),
        parent_env = parent.frame()
    )
    if (is.function(dose)) dose <- dose(model$doses)
    .check_class(dose, "compphysiol_dosing")

    compartment_names <- names(model$compartments)
    has_depot <- any(startsWith(compartment_names, "Depot_"))
    has_release_rate <- any(startsWith(compartment_names, "ReleaseRate_"))
    if (has_depot && has_release_rate) {
        warning(
            "The model contains infusion auxiliary structures from its previous dosing schedule. ",
            "The dosing component was replaced, but those auxiliary compartments, molecules, ",
            "and transports were not removed or rebuilt.",
            call. = FALSE
        )
    }
    model$doses <- dose
    model
}

#' @describeIn dosing Which dosing events are boluses, as a logical vector.
#' @export
is_bolus <- function(dose) {
    .check_class(dose, "compphysiol_dosing")
    .dosing_is_na_col(dose$rate) & is.na(dose$duration)
}

#' @describeIn dosing Which dosing events are infusions, as a logical vector.
#' @export
is_infusion <- function(dose) {
    .check_class(dose, "compphysiol_dosing")
    !is_bolus(dose)
}

#' @describeIn dosing Number of dosing events.
#' @export
length.compphysiol_dosing <- function(x) {
    nrow(as.data.frame(x))
}

#' @describeIn dosing Print a summary; returns `x` invisibly.
#' @export
print.compphysiol_dosing <- function(x, ...) {

    n <- length(x)
    if (n > 0) {

        bol <- is_bolus(x)
        inf <- is_infusion(x)

        target <- ifelse(
            is.na(x$molec), 
            yes = ifelse(
                is.na(x$cmt), 
                yes = "", 
                no = paste0(" in ", x$cmt)
            ),
            no = ifelse(
                is.na(x$cmt), 
                yes = paste0(" of ", x$molec), 
                no = paste0(" of ", x$molec, " in ", x$cmt)
            )
    )

        # assemble string to be printed, differentiating bolus vs infusion events
        dosing_strings <- character(length = n)
        if (any(bol)) {
            dosing_strings[bol] <- paste0(
                "Bolus: ",
                .dosing_format_col(x$amount[bol]),
#                " \u2192 ",
                target[bol],
                " at t = ",
                format(x$time[bol])
            )
        }
        if (any(inf)) {
            dosing_strings[inf] <- paste0(
                "Infusion: ",
                .dosing_format_col(x$amount[inf]),
 #               " \u2192 ",
                target[inf],
                " from t = ",
                format(x$time[inf]),
                " to t = ",
                format(x$time[inf] + x$duration[inf]),
                " (rate = ",
                .dosing_format_col(x$rate[inf]),
                ")"
            )
        }
        cat(" Dosing:\n")
        cat(sprintf('  (%s) %s\n', seq_len(n), dosing_strings), sep = "")
    } else {
        cat(" Dosing: (none)\n")
    }
    invisible(x)
}

#' @describeIn dosing Subset by row index.
#' @export
`[.compphysiol_dosing` <- function(x, i, ...) {
    if (!missing(i)) .check_subset_index(i)
    x_subset <- as.data.frame(x)[i, , drop = FALSE]
    .new_dosing(x_subset)
}

#' @describeIn dosing Combine several objects into one; the dosing events are sorted by time.
#' @export
c.compphysiol_dosing <- function(...) {
    objs <- list(...)
    if (!all(sapply(objs, function(o) inherits(o, "compphysiol_dosing")))) {
        stop("All inputs must be dosing objects.")
    }

    dfs <- lapply(objs, as.data.frame)
    has_duration_units <- vapply(
        dfs,
        function(df) inherits(df$duration, "units"),
        logical(1)
    )
    if (any(has_duration_units)) {
        duration_unit <- units::deparse_unit(
            dfs[[which(has_duration_units)[[1L]]]]$duration
        )
        dfs <- lapply(dfs, function(df) {
            if (!inherits(df$duration, "units") && all(is.na(df$duration))) {
                df$duration <- units::set_units(
                    df$duration,
                    duration_unit,
                    mode = "standard"
                )
            }
            df
        })
    }

    # Combine the data frames by row-binding
    combined_df <- do.call(rbind, dfs)

    # sort by time to ensure correct order of dosing events
    combined_df <- combined_df[order(combined_df$time), ]

    # output as object of class Dosing
    .new_dosing(combined_df)
}

#' @describeIn dosing Convert to a data frame.
#' @export
as.data.frame.compphysiol_dosing <- function(x, ...) {
    class(x) <- "data.frame"
    x
}
