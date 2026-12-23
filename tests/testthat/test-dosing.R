# Scalar dosing tests

dosing_col_values <- function(x) {
    do.call(c, unname(x))
}

test_that("Bolus dosing is created correctly", {
    d <- dosing(time = 0, amount = 100, cmt = "Central", molec = "drug")
    expect_true(is_bolus(d))
    expect_equal(d$time, 0)
    expect_equal(d$amount[[1]], 100)
    expect_equal(d$cmt, "Central")
    expect_equal(d$molec, "drug")
    expect_true(is.na(d$rate[[1]]))
    expect_true(is.na(d$duration))
})

test_that("Infusion dosing with amount+duration works", {
    d <- dosing(amount = 100, time = 0, duration = 10)
    expect_true(is_infusion(d))
    expect_equal(d$rate[[1]], 10)
    expect_equal(d$amount[[1]], 100)
    expect_equal(d$duration, 10)
})

test_that("Infusion dosing with amount+rate works", {
    d <- dosing(amount = 100, time = 0, rate = 20)
    expect_true(is_infusion(d))
    expect_equal(d$duration, 5)   # derived
    expect_equal(d$rate[[1]], 20)
})

test_that("Infusion dosing with rate+duration works", {
    d <- dosing(time = 0, rate = 10, duration = 5)
    expect_true(is_infusion(d))
    expect_equal(d$amount[[1]], 50)    # derived
    expect_equal(d$rate[[1]], 10)
    expect_equal(d$duration, 5)
})

test_that("Invalid dosing definitions throw errors", {
    # missing all three
    expect_error(dosing(time = 0))

    # all three specified inconsistently
    expect_error(dosing(time = 0, amount = 100, rate = 20, duration = 20))
})

test_that("Print output for bolus dosing", {
    d1 <- dosing(time = 0 [h], amount = 50 [mg], cmt = "Central", molec = "drug")
    expect_snapshot(print(d1))
})

test_that("Print output for infusion dosing", {
    d2 <- dosing(time = 5 [h], amount = 100 [mg], duration = 1 [h])
    expect_snapshot(print(d2))
})

# Vectorized dosing tests

test_that("Vectorized dosing times with recycled amounts work", {
    doses <- dosing( time = c(0, 24, 48), amount = 100)

    expect_s3_class(doses, "compphysiol_dosing")
    expect_equal(length(doses), 3)
    expect_equal(dosing_col_values(doses$amount), rep(100, 3))
})

test_that("Vectorized amounts are handled correctly", {
    doses <- dosing(time = c(0, 24, 48), amount = c(100, 200, 300))
    expect_equal(dosing_col_values(doses$amount), c(100, 200, 300))
    expect_equal(doses$time, c(0, 24, 48))
})

test_that("Vectorized infusion dosing with derived duration is handled correctly", {
    doses <- dosing(time = c(0, 24), amount = c(50, 60), rate = 10)
    expect_equal(length(doses), 2)
    expect_all_true(is_infusion(doses))
    expect_equal(doses$duration, c(5, 6))
})

test_that("Vectorized infusion dosing with derived rate is handled correctly", {
    doses <- dosing(time = c(0, 24), amount = 100, duration = c(5, 10))
    expect_equal(dosing_col_values(doses$rate), c(20, 10))
})

test_that("Dosing constructor throws error for invalid argument lengths", {
    # time and amount lengths mismatch that cannot be recycled
    expect_error(dosing(time = c(0, 12, 24), amount = c(100, 200)))
})

test_that("Dosing class can be used in add_dosing()", {

    model <- compartment_model()
    doses <- dosing(time = c(0, 24, 48), amount = 100)
    expect_silent(model <- add_dosing(model, dose = doses))
    expect_true(length(model$doses) >= 3)
})

# Concatenation and subsetting tests

test_that("Concatenating dosing objects works", {
    d1 <- dosing(time = 0, amount = 100)
    d2 <- dosing(time = 24, amount = 100)

    doses_combined <- c(d1, d2)
    expect_s3_class(doses_combined, "compphysiol_dosing")
    expect_equal(length(doses_combined), 2)
    expect_equal(doses_combined$time, c(0, 24))
    expect_equal(dosing_col_values(doses_combined$amount), c(100, 100))
})

test_that("Concatenating dosing objects preserves incompatible amount units", {
    d1 <- dosing(time = 0 [h], amount = 100 [mg])
    d2 <- dosing(time = 1 [h], amount = 10 [mg/h])

    doses_combined <- c(d1, d2)

    expect_s3_class(doses_combined, "compphysiol_dosing")
    expect_equal(length(doses_combined), 2)
    expect_true(is.list(doses_combined$amount))
    expect_equal(doses_combined$amount[[1]], units::set_units(100, "mg", mode = "standard"))
    expect_equal(doses_combined$amount[[2]], units::set_units(10, "mg/h", mode = "standard"))
})

test_that("Subsetting dosing objects works", {
    doses <- dosing(time = c(0, 24, 48), amount = c(100, 200, 300))
    doses_subset <- doses[1:2]

    expect_s3_class(doses_subset, "compphysiol_dosing")
    expect_equal(length(doses_subset), 2)
    expect_equal(doses_subset$time, c(0, 24))
    expect_equal(dosing_col_values(doses_subset$amount), c(100, 200))
    expect_error(doses[NA_integer_], "must not contain NA")
})

# Dosing with units tests

test_that("Dosing with units is created correctly (single dose)", {

    amt <- units::set_units(100, "mg")
    t <- units::set_units(0, "h")

    d1 <- dosing(time = 0, amount = 100, time_unit = "h", amount_unit = "mg")
    expect_equal(d1$time, t)
    expect_equal(d1$amount[[1]], amt)

    d2 <- dosing(time = t, amount = amt)
    expect_equal(d2$time, t)
    expect_equal(d2$amount[[1]], amt)

    d3 <- dosing(time = 0 [h], amount = 100 [mg])
    expect_equal(d3$time, t)
    expect_equal(d3$amount[[1]], amt)
})

test_that("Dosing with units is created correctly (multiple doses)", {
    
    t12 <- units::set_units(c(0, 24), "h")
    amt1 <- units::set_units(100, "mg")
    amt2 <- units::set_units(200, "mg")
    amt12 <- units::set_units(c(100, 200), "mg")

    d1 <- dosing(time = t12, amount = amt1)
    expect_equal(d1$time, t12)
    expect_equal(dosing_col_values(d1$amount), rep(amt1, 2))

    d2 <- dosing(time = t12, amount = amt12)
    expect_equal(d2$time, t12)
    expect_equal(dosing_col_values(d2$amount), amt12)
})

test_that("Concatenating boluses and infusions preserves infusion duration units in any order", {
    inf <- dosing(time = 10 [d], amount = 1800 [ug], duration = 30 [d], molec = "X", cmt = "cen")
    bolus <- dosing(time = 0 [h], amount = 100 [ug], molec = "X", cmt = "cen")

    bolus_first <- c(bolus, inf)
    inf_first <- c(inf, bolus)

    expect_true(inherits(bolus_first$duration, "units"))
    expect_equal(bolus_first$duration, units::set_units(c(NA_real_, 30), "d", mode = "standard"))
    expect_equal(inf_first$duration, units::set_units(c(NA_real_, 30), "d", mode = "standard"))
    expect_identical(is_bolus(bolus_first), c(TRUE, FALSE))
    expect_identical(is_infusion(bolus_first), c(FALSE, TRUE))

    out_bolus_first <- capture.output(print(bolus_first))
    out_inf_first <- capture.output(print(inf_first))
    expect_true(any(grepl("Bolus: 100 \\[ug\\] of X in cen at t = 0 \\[h\\]", out_bolus_first)))
    expect_true(any(grepl("Infusion: 1800 \\[ug\\] of X in cen from t = 240 \\[h\\] to t = 960 \\[h\\]", out_bolus_first)))
    expect_true(any(grepl("Bolus: 100 \\[ug\\] of X in cen at t = 0 \\[d\\]", out_inf_first)))
    expect_true(any(grepl("Infusion: 1800 \\[ug\\] of X in cen from t = 10 \\[d\\] to t = 40 \\[d\\]", out_inf_first)))

    multi <- c(bolus, dosing(), bolus, inf)
    expect_equal(multi$duration, units::set_units(c(NA_real_, NA_real_, 30), "d", mode = "standard"))

    inf_h <- dosing(time = 2 [d], amount = 100 [ug], duration = 12 [h], molec = "X", cmt = "cen")
    multi_units <- c(bolus, inf_h, inf)
    expect_equal(multi_units$duration, units::set_units(c(NA_real_, 12, 720), "h", mode = "standard"))

    boluses_only <- c(bolus, bolus)
    expect_false(inherits(boluses_only$duration, "units"))
    expect_true(all(is.na(boluses_only$duration)))
})

test_that("Combined bolus and infusion schedules work in experiments and simulation regardless of order", {
    inf <- dosing(time = 10 [d], amount = 1800 [ug], duration = 30 [d], molec = "X", cmt = "cen")
    bolus <- dosing(time = 0 [h], amount = 100 [ug], molec = "X", cmt = "cen")

    exp_bolus_first <- experiment(dosing = c(bolus, inf), start = 0 [h])
    exp_inf_first <- experiment(dosing = c(inf, bolus), start = 0 [h])
    expect_s3_class(exp_bolus_first, "compphysiol_experiments")
    expect_s3_class(exp_inf_first, "compphysiol_experiments")

    base_model <- compartment_model() |>
        add_compartment(name = "cen", volume = 1 [L]) |>
        add_molecule(name = "X", cmt = "cen", initial = 0 [ug], type = "amount") |>
        add_transport(from = "cen", to = NULL, molec = "X", const = 0.1 [1/d]) |>
        add_observable(C = c[X, cen])

    sim_bolus_first <- base_model |>
        add_dosing(dose = c(bolus, inf)) |>
        simulate(time = seq(0, 40, by = 10) [d])
    sim_inf_first <- base_model |>
        add_dosing(dose = c(inf, bolus)) |>
        simulate(time = seq(0, 40, by = 10) [d])

    expect_equal(sim_bolus_first$states$a_X_cen, sim_inf_first$states$a_X_cen)
    expect_equal(sim_bolus_first$observables$value, sim_inf_first$observables$value)

    sched <- observation_schedule(seq(0, 40, by = 10) [d], "C")
    sim_exp_bolus_first <- simulate(
        base_model,
        experiment = experiment(dosing = c(bolus, inf), observations = sched, start = 0 [h])
    )
    sim_exp_inf_first <- simulate(
        base_model,
        experiment = experiment(dosing = c(inf, bolus), observations = sched, start = 0 [h])
    )
    expect_equal(sim_exp_bolus_first$observables$value, sim_exp_inf_first$observables$value)
})

