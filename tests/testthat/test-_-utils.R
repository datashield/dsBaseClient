#
# Tests
#

# context("utils::.checkArgProvided")
test_that(".checkArgProvided names the argument and reports the calling function", {
    check <- function(x) .checkArgProvided(x, "the name of the input vector")

    expect_null(check("a"))
    error <- expect_error(check(NULL), "`x` must be the name of the input vector")
    expect_equal(error$call, quote(check(NULL)))
})

# context("utils::.abortInvalidChoice")
test_that(".abortInvalidChoice lists the allowed values and the value given", {
    type <- "pooled"
    expect_error(.abortInvalidChoice("type", c("combine", "split")), "`type` must be \"combine\" or \"split\", not \"pooled\"")
    expect_error(.abortInvalidChoice("type", c("both", "combine", "split")), "`type` must be \"both\", \"combine\", or \"split\", not \"pooled\"")
    type <- 0
    expect_error(.abortInvalidChoice("type", c("combine", "split")), "not 0")
    type <- NULL
    expect_error(.abortInvalidChoice("type", c("combine", "split")), "not `NULL`")
})

# context("utils::.resolveNewobjName")
test_that(".resolveNewobjName applies the default before validating", {
    expect_equal(.resolveNewobjName(NULL, "x.newobj"), "x.newobj")
    expect_equal(.resolveNewobjName("my.obj", "x.newobj"), "my.obj")
})

test_that(".resolveNewobjName rejects anything but a single character string", {
    expect_error(.resolveNewobjName(23, "x.newobj"), "`newobj` must be a single character string")
    expect_error(.resolveNewobjName(c("a", "b"), "x.newobj"), "`newobj` must be a single character string")
    expect_error(.resolveNewobjName(23, "x.newobj"), "not 23")
    expect_error(.checkNewobjName(NULL), "not `NULL`")
})

# context("utils::.verifyDatasources")
test_that(".verifyDatasources rejects objects that are not connections", {
    expect_error(.verifyDatasources(list(1)), "`datasources` must be a list of <DSConnection> objects")
    expect_error(.verifyDatasources(list(1)), "Element 1 is 1\\.")
})

# context("utils::.checkClassConsistency")
test_that(".checkClassConsistency compares the chosen field across studies", {
    same <- list(a = list(class = "numeric"), b = list(class = "numeric"))
    different <- list(a = list(class = "numeric"), b = list(class = "factor"))

    expect_null(.checkClassConsistency(same))
    expect_error(.checkClassConsistency(different), "The input object must have the same class")
    expect_error(.checkClassConsistency(different, objectName = "D"), "\"D\" must have the same class")
    expect_error(.checkClassConsistency(different), "\"b\" has class <factor>")
})

# context("utils::.seedAsText")
test_that(".seedAsText converts the seed and rejects anything that isn't a number", {
    expect_equal(.seedAsText(NULL), "NULL")
    expect_equal(.seedAsText(27), "27")
    expect_error(.seedAsText("a"), "`seed.as.integer` must be an integer or `NULL`")
    expect_error(.seedAsText("a"), "not \"a\"")
})

# context("utils::.checkArgsSet")
test_that(".checkArgsSet names every argument", {
    expect_null(.checkArgsSet(a = 1, b = 2))
    expect_error(.checkArgsSet(a = NULL, b = 2), "`a` and `b` must all be set")
    expect_error(.checkArgsSet(a = NULL, b = 2), "`a` is `NULL`")
})

# context("utils::.checkOffsetInFormula")
test_that(".checkOffsetInFormula rejects offset() and weights() terms in the formula", {
    expect_null(.checkOffsetInFormula("y~x"))
    expect_null(.checkOffsetInFormula("y~x+D$weights_kg+offset_var"))
    expect_error(.checkOffsetInFormula("y~offset(x)"), "Found `offset\\(x\\)`") # nolint: nonportable_path_linter. Regex, not a file path
    expect_error(.checkOffsetInFormula("y~x+weights(w)"), "can't contain `offset\\(\\)` or `weights\\(\\)`") # nolint: nonportable_path_linter. Regex, not a file path
    expect_error(.checkOffsetInFormula(y ~ x + offset(z)), "Found `offset\\(z\\)`") # nolint: nonportable_path_linter. Regex, not a file path
})

# context("utils::.poolStudyEstimates")
test_that(".poolStudyEstimates reproduces the original pooling matrix", {
    betas <- matrix(c(0.5, 1.2, 0.7, 1.0, 0.4, 1.4), nrow = 2, dimnames = list(c("(Intercept)", "x"), c("betas a", "betas b", "betas c")))
    ses <- matrix(c(0.1, 0.2, 0.15, 0.25, 0.12, 0.3), nrow = 2, dimnames = list(c("(Intercept)", "x"), c("ses a", "ses b", "ses c")))
    expected <- matrix(NA, nrow = 2, ncol = 6)
    dimnames(expected) <- list(dimnames(betas)[[1]], c("pooled.ML", "se.ML", "pooled.REML", "se.REML", "pooled.FE", "se.FE"))
    for (p in 1:2) {
        rma.ML <- metafor::rma(yi = betas[p, ], sei = ses[p, ], method = "ML")
        rma.REML <- metafor::rma(yi = betas[p, ], sei = ses[p, ], method = "REML")
        rma.FE <- metafor::rma(yi = betas[p, ], sei = ses[p, ], method = "FE")
        expected[p, 1] <- rma.ML$beta
        expected[p, 2] <- rma.ML$se
        expected[p, 3] <- rma.REML$beta
        expected[p, 4] <- rma.REML$se
        expected[p, 5] <- rma.FE$beta
        expected[p, 6] <- rma.FE$se
    }

    expect_identical(.poolStudyEstimates(betas, ses)$SLMA.pooled.ests.matrix, expected)
})

test_that(".poolStudyEstimates keeps the coefficient names with one study", {
    betas <- matrix(c(0.5, 1.2), nrow = 2, dimnames = list(c("(Intercept)", "x"), "betas a"))
    ses <- matrix(c(0.1, 0.2), nrow = 2, dimnames = list(c("(Intercept)", "x"), "ses a"))

    pooled <- .poolStudyEstimates(betas, ses)

    expect_equal(rownames(pooled$SLMA.pooled.ests.matrix), c("(Intercept)", "x"))
    expect_equal(unname(pooled$SLMA.pooled.ests.matrix[, "pooled.ML"]), c(0.5, 1.2))
    expect_equal(pooled$SLMA.heterogeneity$coefficient, rep(c("(Intercept)", "x"), each = 3))
    expect_true(all(pooled$SLMA.heterogeneity$k == 1))
    expect_equal(pooled$SLMA.heterogeneity$Q, rep(0, 6))
    expect_equal(pooled$SLMA.heterogeneity$Qp, rep(1, 6))
})

test_that(".poolStudyEstimates returns one row of statistics per coefficient and method", {
    betas <- matrix(c(0.5, 1.2, 0.7, 1.0, 0.4, 1.4), nrow = 2, dimnames = list(c("(Intercept)", "x"), c("betas a", "betas b", "betas c")))
    ses <- matrix(c(0.1, 0.2, 0.15, 0.25, 0.12, 0.3), nrow = 2, dimnames = list(c("(Intercept)", "x"), c("ses a", "ses b", "ses c")))

    pooled <- .poolStudyEstimates(betas, ses)
    heterogeneity <- pooled$SLMA.heterogeneity

    expect_s3_class(heterogeneity, "data.frame")
    expect_equal(dim(heterogeneity), c(6, 9))
    expect_equal(names(heterogeneity), c("coefficient", "method", "k", "z", "p", "tau2", "I2", "Q", "Qp"))
    expect_equal(heterogeneity$coefficient, rep(c("(Intercept)", "x"), each = 3))
    expect_equal(heterogeneity$method, rep(c("ML", "REML", "FE"), 2))
    expect_true(all(heterogeneity$k == 3))
    expect_equal(heterogeneity$tau2[heterogeneity$method == "FE"], c(0, 0))
    expect_equal(heterogeneity$Q[1:3], rep(heterogeneity$Q[1], 3))
    expect_true(all(heterogeneity$p >= 0 & heterogeneity$p <= 1))
    expect_equal(heterogeneity$z[1], unname(pooled$SLMA.pooled.ests.matrix[1, "pooled.ML"] / pooled$SLMA.pooled.ests.matrix[1, "se.ML"]))
})

# context("utils::.describeConvergence")
test_that(".describeConvergence keeps every lme4 message and names the study", {
    converged <- list(optinfo = list(conv = list(lme4 = list())))
    failed <- list(optinfo = list(conv = list(lme4 = list(messages = c("unable to evaluate scaled gradient", "Model failed to converge")))))

    expect_no_warning(described <- .describeConvergence(list(converged, failed, list()), c("a", "b", "c")))
    expect_equal(described, c(
        "a: no convergence error reported",
        "b: unable to evaluate scaled gradient; Model failed to converge",
        "c: no convergence error reported"
    ))
})

# context("utils::.inform")
test_that(".inform reports progress only when datashield.verbose is set", {
    report <- function(step) .inform("Step {step} done.")

    withr::local_options(datashield.verbose = FALSE)
    expect_no_message(report(1))
    withr::local_options(datashield.verbose = TRUE)
    expect_message(report(2), "Step 2 done", class = "datashield_verbose")
})
