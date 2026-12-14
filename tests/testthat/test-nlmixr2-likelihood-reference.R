test_that("mixed endpoint sampling likelihood restores only lognormal response Jacobians", {
    skip_if_not_installed("nlmixr2est")
    skip_on_cran()
    base <- interop_fixture()$export$problem
    model <- add_observable(base$model, D = exp(CL/10))
    studies <- c(first=experiment(observations=observation_data(time=c(1,2,4),
        observable=c("C","D","C"),value=c(9,2.8,11))),
        second=experiment(observations=observation_data(time=c(1,2,4),
        observable=c("C","D","C"),value=c(8.5,2.5,10))))
    problem <- estimation_problem(model,studies,
        c(base$parameters,sdlog=parameter_spec(.2)),
        statistical_model(CL=normal(mean="mu",sd="omega"),C=normal(sd="sigma"),
                          D=lognormal(sdlog="sdlog")))
    exported <- to_nlmixr2(problem)
    native <- suppressMessages(nlmixr2est::nlmixr2(exported$model,exported$data,"impmap",
        control=nlmixr2est::impmapControl(nIter=0,isample=1000L,print=0,covMethod="")))
    reference <- sum(vapply(list(c(9,2.8,11),c(8.5,2.5,10)),function(y) {
        transformed <- c(y[1],log(y[2]),y[3])
        loading <- c(1,.1,1)
        covariance <- outer(loading,loading)+diag(c(4,.04,4))
        residual <- transformed-10*loading
        as.numeric((3*log(2*pi)+determinant(covariance,logarithm=TRUE)$modulus+
            t(residual)%*%solve(covariance,residual))/2)+log(y[2])
    },numeric(1)))
    expect_equal(.nlmixr2_sampling_nll(native,exported),reference,tolerance=1e-4)
})

test_that("proportional normal sampling likelihood agrees with independent integration", {
    skip_if_not_installed("nlmixr2est")
    skip_on_cran()
    base <- interop_fixture()$export$problem
    specs <- base$parameters
    specs$sigma <- parameter_spec(.2)
    problem <- estimation_problem(base$model,base$experiments,specs,
        statistical_model(CL=normal(mean="mu",sd="omega"),C=normal(sd=proportional("sigma"))))
    exported <- to_nlmixr2(problem)
    native <- suppressMessages(nlmixr2est::nlmixr2(exported$model,exported$data,"impmap",
        control=nlmixr2est::impmapControl(nIter=0,isample=3000L,impSeed=42,print=0,covMethod="")))
    reference <- sum(vapply(list(c(9,10.5,11),c(8.5,9.5,10)),function(y) {
        density <- Vectorize(function(eta) {
            exp(sum(dnorm(y,10+eta,.2*abs(10+eta),log=TRUE))+dnorm(eta,log=TRUE))
        })
        -log(integrate(density,-Inf,Inf,rel.tol=1e-9)$value)
    },numeric(1)))
    expect_equal(.nlmixr2_sampling_nll(native,exported),reference,tolerance=.005)
})

test_that("unit-aware sampling likelihood matches the analytic density in supplied units", {
    skip_if_not_installed("nlmixr2est")
    skip_on_cran()
    model <- compartment_model() |>
        add_compartment(name="Central",volume=1 [L]) |>
        add_molecule(name="drug",cmt="Central",initial=100 [mg],type="amount") |>
        add_transport(from="Central",to=NULL,molec="drug",rate="CL * c[drug, Central]") |>
        add_observable(C=CL)
    u <- units::set_units(1,"L/h",mode="standard")
    studies <- c(first=experiment(observations=observation_data(
        time=with_units(c(1,2,4) [h]),observable="C",value=c(9,10.5,11)*u)),
        second=experiment(observations=observation_data(
        time=with_units(c(1,2,4) [h]),observable="C",value=c(8.5,9.5,10)*u)))
    problem <- estimation_problem(model,studies,
        c(mu=parameter_spec(10 [L/h]),omega=parameter_spec(1 [L/h]),sigma=parameter_spec(2 [L/h])),
        statistical_model(CL=normal(mean="mu",sd="omega"),C=normal(sd="sigma")))
    exported <- to_nlmixr2(problem,dimensions=list(time="min",length="dm",mass="mg"))
    native <- suppressMessages(nlmixr2est::nlmixr2(exported$model,exported$data,"focei",
        control=nlmixr2est::foceiControl(maxOuterIterations=0,print=0,covMethod="")))
    result <- suppressMessages(from_nlmixr2(native,exported,likelihood="impmap",
        likelihood_control=list(isample=1000L)))
    expect_equal(result$neg_log_lik,independent_interop_nll("normal"),tolerance=1e-3)
    expect_equal(exported$log_likelihood_unit_jacobian,6*log(60),tolerance=1e-10)
    expect_equal(as.numeric(coef(result)$mu),10,tolerance=1e-6)
    expect_true(inherits(coef(result)$mu,"units"))
})

test_that("evaluation-only IMPMAP is exact and parameter-preserving with time-varying covariates", {
    skip_if_not_installed("nlmixr2est")
    skip_on_cran()
    # nlmixr2est PR #1554: imp-family methods regressed time-varying mu-referenced
    # covariates on baseline values. Exports must not be mu-referenced, and the
    # evaluation stage must neither move parameters nor bias the likelihood.
    model <- compartment_model() |>
        add_compartment(name="Central",volume=1) |>
        add_molecule(name="drug",cmt="Central",initial=100,type="amount") |>
        add_transport(from="Central",to=NULL,molec="drug",rate="CL * c[drug, Central]") |>
        add_equation(CL="CLref * exp(bx * X)") |>
        add_observable(C=log(CL))
    xs <- list(c(0,1,1.5,2),c(0,.5,1,1.5)); ys <- list(c(1.8,1.5,1.2),c(2.1,1.6,1.4))
    studies <- do.call(c,setNames(lapply(1:2,function(i) experiment(
        parameters=parameters(X=interpolate(c(0,1,2,4),xs[[i]],method="locf")),
        observations=observation_data(time=c(1,2,4),observable="C",value=ys[[i]]))),c("first","second")))
    problem <- estimation_problem(model,studies,
        c(mu=parameter_spec(10,transform="log"),bx=parameter_spec(-.3),
          omega=parameter_spec(.3),sigma=parameter_spec(.2)),
        statistical_model(CLref=lognormal(median="mu",sdlog="omega"),C=normal(sd="sigma")))
    exported <- to_nlmixr2(problem)
    ui <- suppressMessages(nlmixr2est::nlmixr2(exported$model))
    expect_equal(nrow(ui$muRefDataFrame),0L)
    native <- suppressMessages(nlmixr2est::nlmixr2(exported$model,exported$data,"impmap",
        control=nlmixr2est::impmapControl(nIter=0,isample=1000L,impSeed=42,print=0,covMethod="")))
    expect_true(isTRUE(native$impEonly))
    expect_equal(unname(native$theta),c(log(10),-.3,.2))
    expect_equal(native$omega[1,1],.09)
    # C = log(mu) + bx*X(t) + eta + eps with X evaluated by LOCF at 1, 2, 4.
    reference <- sum(vapply(1:2,function(i) {
        r <- ys[[i]]-(log(10)-.3*xs[[i]][2:4]); v <- matrix(.09,3,3)+diag(.04,3)
        as.numeric((3*log(2*pi)+determinant(v,logarithm=TRUE)$modulus+t(r)%*%solve(v,r))/2)
    },numeric(1)))
    expect_equal(.nlmixr2_sampling_nll(native,exported),reference,tolerance=1e-4)
})
