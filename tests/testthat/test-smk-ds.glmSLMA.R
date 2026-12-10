#-------------------------------------------------------------------------------
# Copyright (c) 2019-2022 University of Newcastle upon Tyne. All rights reserved.
# Copyright (c) 2022-2025 Arjuna Technologies, Newcastle upon Tyne. All rights reserved.
#
# This program and the accompanying materials
# are made available under the terms of the GNU Public License v3.0.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#-------------------------------------------------------------------------------

#
# Set up
#

# context("ds.glmSLMA::smk::setup")

connect.studies.dataset.cnsim(list("LAB_TSC", "LAB_TRIG", "MEDI_LPD", "DIS_AMI", "DIS_DIAB", "GENDER"))

test_that("setup", {
    ds_expect_variables(c("D"))
})

#
# Tests
#

# context("ds.glmSLMA::smk::gaussian")
test_that("simple glmSLMA, gaussian", {
    glmSLMA.res <- ds.glmSLMA('D$LAB_TSC~D$LAB_TRIG', family="gaussian")

    expect_equal(class(glmSLMA.res), c("dsGlmSLMA", "dsModel", "list"))
    expect_false(any(grepl('attr(,"class")', capture.output(print(glmSLMA.res)), fixed = TRUE)))
    expect_length(glmSLMA.res, 8)
    expect_equal(glmSLMA.res$num.valid.studies, 3)
    expect_equal(names(glmSLMA.res$output.summary)[1:3], c("sim1", "sim2", "sim3"))
    expect_equal(colnames(glmSLMA.res$betamatrix.all), c("betas sim1", "betas sim2", "betas sim3"))
    expect_equal(colnames(glmSLMA.res$sematrix.all), c("ses sim1", "ses sim2", "ses sim3"))
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$SLMA.pooled.ests.matrix))
    expect_s3_class(glmSLMA.res$SLMA.heterogeneity, "data.frame")
    expect_equal(dim(glmSLMA.res$SLMA.heterogeneity), c(6, 9))
    expect_equal(names(glmSLMA.res$SLMA.heterogeneity), c("coefficient", "method", "k", "z", "p", "tau2", "I2", "Q", "Qp"))
    expect_equal(glmSLMA.res$SLMA.heterogeneity$coefficient, rep(c("(Intercept)", "D$LAB_TRIG"), each = 3))
    expect_equal(glmSLMA.res$SLMA.heterogeneity$method, rep(c("ML", "REML", "FE"), 2))
    expect_true(all(glmSLMA.res$SLMA.heterogeneity$k == 3))
    expect_equal(glmSLMA.res$SLMA.heterogeneity$tau2[glmSLMA.res$SLMA.heterogeneity$method == "FE"], c(0, 0))
    expect_true(all(glmSLMA.res$SLMA.heterogeneity$p >= 0 & glmSLMA.res$SLMA.heterogeneity$p <= 1))
    expect_length(glmSLMA.res$output.summary, 3)
    expect_length(glmSLMA.res$output.summary$sim1, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim1$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim1$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim1$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim1$aic, 5460.549, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$iter, 2)
    expect_equal(glmSLMA.res$output.summary$sim1$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim1$dispersion, 1.211496, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$Ntotal, 2163)
    expect_equal(glmSLMA.res$output.summary$sim1$Nvalid, 1801)
    expect_equal(glmSLMA.res$output.summary$sim1$Nmissing, 362)
    expect_length(glmSLMA.res$output.summary$sim2, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim2$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim2$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim2$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim2$aic, 7490.000, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$iter, 2)
    expect_equal(glmSLMA.res$output.summary$sim2$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim2$dispersion, 1.13414, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$Ntotal, 3088)
    expect_equal(glmSLMA.res$output.summary$sim2$Nvalid, 2526)
    expect_equal(glmSLMA.res$output.summary$sim2$Nmissing, 562)
    expect_length(glmSLMA.res$output.summary$sim3, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim3$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim3$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim3$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim3$aic, 10256.000, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$iter, 2)
    expect_equal(glmSLMA.res$output.summary$sim3$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim3$dispersion, 1.12, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$Ntotal, 4128)
    expect_equal(glmSLMA.res$output.summary$sim3$Nvalid, 3473)
    expect_equal(glmSLMA.res$output.summary$sim3$Nmissing, 655)
    ds_expect_variables(c("D", "new.glm.obj"))
})

# context("ds.glmSLMA::smk::gaussian-assigned")
test_that("simple glmSLMA, gaussian-assigned", {
    glmSLMA.res <- ds.glmSLMA('D$LAB_TSC~D$LAB_TRIG', family="gaussian", newobj="glmSLMA_1.newobj")
    
    expect_length(glmSLMA.res, 8)
    expect_equal(glmSLMA.res$num.valid.studies, 3)
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$SLMA.pooled.ests.matrix))
    expect_length(glmSLMA.res$output.summary, 3)
    expect_length(glmSLMA.res$output.summary$sim1, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim1$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim1$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim1$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim1$aic, 5460.549, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$iter, 2)
    expect_equal(glmSLMA.res$output.summary$sim1$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim1$dispersion, 1.211496, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$Ntotal, 2163)
    expect_equal(glmSLMA.res$output.summary$sim1$Nvalid, 1801)
    expect_equal(glmSLMA.res$output.summary$sim1$Nmissing, 362)
    expect_length(glmSLMA.res$output.summary$sim2, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim2$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim2$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim2$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim2$aic, 7490.000, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$iter, 2)
    expect_equal(glmSLMA.res$output.summary$sim2$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim2$dispersion, 1.13414, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$Ntotal, 3088)
    expect_equal(glmSLMA.res$output.summary$sim2$Nvalid, 2526)
    expect_equal(glmSLMA.res$output.summary$sim2$Nmissing, 562)
    expect_length(glmSLMA.res$output.summary$sim3, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim3$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim3$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim3$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim3$aic, 10256.000, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$iter, 2)
    expect_equal(glmSLMA.res$output.summary$sim3$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim3$dispersion, 1.12, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$Ntotal, 4128)
    expect_equal(glmSLMA.res$output.summary$sim3$Nvalid, 3473)
    expect_equal(glmSLMA.res$output.summary$sim3$Nmissing, 655)
    ds_expect_variables(c("D", "new.glm.obj", "glmSLMA_1.newobj"))
})

# context("ds.glmSLMA::smk::binomial")
test_that("simple glmSLMA, binomial", {
    ds.asCharacter('D$MEDI_LPD', 'str.medi.lpd')
    ds.asNumeric('str.medi.lpd', 'num.medi.lpd')
    ds.asCharacter('D$GENDER',   'str.gender')
    ds.asNumeric('str.gender',   'num.gender')
    ds.asCharacter('D$DIS_DIAB', 'str.dis.diab')
    ds.asNumeric('str.dis.diab', 'num.dis.diab')

    glmSLMA.res <- ds.glmSLMA('num.medi.lpd~num.gender*num.dis.diab', family="binomial")

    expect_length(glmSLMA.res, 8)
    expect_equal(glmSLMA.res$num.valid.studies, 3)
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$SLMA.pooled.ests.matrix))
    expect_length(glmSLMA.res$output.summary, 3)
    expect_length(glmSLMA.res$output.summary$sim1, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim1$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim1$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim1$rank, 4)
    expect_equal(glmSLMA.res$output.summary$sim1$aic, 442.507, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$iter, 15)
    expect_equal(glmSLMA.res$output.summary$sim1$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim1$dispersion, 1.000, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$Ntotal, 2163)
    expect_equal(glmSLMA.res$output.summary$sim1$Nvalid, 2163)
    expect_equal(glmSLMA.res$output.summary$sim1$Nmissing, 0)
    expect_length(glmSLMA.res$output.summary$sim2, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim2$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim2$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim2$rank, 4)
    expect_equal(glmSLMA.res$output.summary$sim2$aic, 568, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$iter, 7)
    expect_equal(glmSLMA.res$output.summary$sim2$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim2$dispersion, 1.00, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$Ntotal, 3088)
    expect_equal(glmSLMA.res$output.summary$sim2$Nvalid, 3088)
    expect_equal(glmSLMA.res$output.summary$sim2$Nmissing, 0)
    expect_length(glmSLMA.res$output.summary$sim3, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim3$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim3$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim3$rank, 4)
    expect_equal(glmSLMA.res$output.summary$sim3$aic, 673, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$iter, 7)
    expect_equal(glmSLMA.res$output.summary$sim3$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim3$dispersion, 1.00, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$Ntotal, 4128)
    expect_equal(glmSLMA.res$output.summary$sim3$Nvalid, 4128)
    expect_equal(glmSLMA.res$output.summary$sim3$Nmissing, 0)
    ds_expect_variables(c("D", "new.glm.obj", "glmSLMA_1.newobj", "str.medi.lpd", "num.medi.lpd",
                          "str.gender", "num.gender", "str.dis.diab", "num.dis.diab"))
})

# context("ds.glmSLMA::smk::binomial-assigned")
test_that("simple glmSLMA, binomial-assigned", {
    ds.asCharacter('D$MEDI_LPD', 'str.medi.lpd')
    ds.asNumeric('str.medi.lpd', 'num.medi.lpd')
    ds.asCharacter('D$GENDER',   'str.gender')
    ds.asNumeric('str.gender',   'num.gender')
    ds.asCharacter('D$DIS_DIAB', 'str.dis.diab')
    ds.asNumeric('str.dis.diab', 'num.dis.diab')

    glmSLMA.res <- ds.glmSLMA('num.medi.lpd~num.gender*num.dis.diab', family="binomial", newobj="glmSLMA_2.newobj")

    expect_length(glmSLMA.res, 8)
    expect_equal(glmSLMA.res$num.valid.studies, 3)
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$SLMA.pooled.ests.matrix))
    expect_length(glmSLMA.res$output.summary, 3)
    expect_length(glmSLMA.res$output.summary$sim1, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim1$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim1$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim1$rank, 4)
    expect_equal(glmSLMA.res$output.summary$sim1$aic, 442.507, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$iter, 15)
    expect_equal(glmSLMA.res$output.summary$sim1$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim1$dispersion, 1.000, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$Ntotal, 2163)
    expect_equal(glmSLMA.res$output.summary$sim1$Nvalid, 2163)
    expect_equal(glmSLMA.res$output.summary$sim1$Nmissing, 0)
    expect_length(glmSLMA.res$output.summary$sim2, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim2$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim2$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim2$rank, 4)
    expect_equal(glmSLMA.res$output.summary$sim2$aic, 568, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$iter, 7)
    expect_equal(glmSLMA.res$output.summary$sim2$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim2$dispersion, 1.00, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$Ntotal, 3088)
    expect_equal(glmSLMA.res$output.summary$sim2$Nvalid, 3088)
    expect_equal(glmSLMA.res$output.summary$sim2$Nmissing, 0)
    expect_length(glmSLMA.res$output.summary$sim3, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim3$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim3$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim3$rank, 4)
    expect_equal(glmSLMA.res$output.summary$sim3$aic, 673, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$iter, 7)
    expect_equal(glmSLMA.res$output.summary$sim3$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim3$dispersion, 1.00, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$Ntotal, 4128)
    expect_equal(glmSLMA.res$output.summary$sim3$Nvalid, 4128)
    expect_equal(glmSLMA.res$output.summary$sim3$Nmissing, 0)
    ds_expect_variables(c("D", "new.glm.obj", "glmSLMA_1.newobj", "glmSLMA_2.newobj", "str.medi.lpd", "num.medi.lpd",
                          "str.gender", "num.gender", "str.dis.diab", "num.dis.diab"))
})

# context("ds.glmSLMA::smk::poisson")
test_that("simple glmSLMA, poisson", {
    glmSLMA.res <- ds.glmSLMA('D$LAB_TSC~D$LAB_TRIG', family="poisson")

    expect_length(glmSLMA.res, 8)
    expect_equal(glmSLMA.res$num.valid.studies, 3)
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$SLMA.pooled.ests.matrix))
    expect_length(glmSLMA.res$output.summary, 3)
    expect_length(glmSLMA.res$output.summary$sim1, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim1$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim1$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim1$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim1$aic, Inf, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$iter, 4)
    expect_equal(glmSLMA.res$output.summary$sim1$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim1$dispersion, 1.000, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$Ntotal, 2163)
    expect_equal(glmSLMA.res$output.summary$sim1$Nvalid, 1801)
    expect_equal(glmSLMA.res$output.summary$sim1$Nmissing, 362)
    expect_length(glmSLMA.res$output.summary$sim2, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim2$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim2$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim2$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim2$aic, Inf, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$iter, 4)
    expect_equal(glmSLMA.res$output.summary$sim2$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim2$dispersion, 1.00, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$Ntotal, 3088)
    expect_equal(glmSLMA.res$output.summary$sim2$Nvalid, 2526)
    expect_equal(glmSLMA.res$output.summary$sim2$Nmissing, 562)
    expect_length(glmSLMA.res$output.summary$sim3, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim3$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim3$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim3$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim3$aic, Inf, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$iter, 4)
    expect_equal(glmSLMA.res$output.summary$sim3$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim3$dispersion, 1.00, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$Ntotal, 4128)
    expect_equal(glmSLMA.res$output.summary$sim3$Nvalid, 3473)
    expect_equal(glmSLMA.res$output.summary$sim3$Nmissing, 655)
    ds_expect_variables(c("D", "new.glm.obj", "glmSLMA_1.newobj", "glmSLMA_2.newobj", "str.medi.lpd", "num.medi.lpd",
                          "str.gender", "num.gender", "str.dis.diab", "num.dis.diab"))
})

# context("ds.glmSLMA::smk::poisson-assigned")
test_that("simple glmSLMA, poisson-assigned", {
    glmSLMA.res <- ds.glmSLMA('D$LAB_TSC~D$LAB_TRIG', family="poisson", newobj="glmSLMA_3.newobj")

    expect_length(glmSLMA.res, 8)
    expect_equal(glmSLMA.res$num.valid.studies, 3)
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.all))
    expect_true("matrix" %in% class(glmSLMA.res$betamatrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$sematrix.valid))
    expect_true("matrix" %in% class(glmSLMA.res$SLMA.pooled.ests.matrix))
    expect_length(glmSLMA.res$output.summary, 3)
    expect_length(glmSLMA.res$output.summary$sim1, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim1$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim1$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim1$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim1$aic, Inf, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$iter, 4)
    expect_equal(glmSLMA.res$output.summary$sim1$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim1$dispersion, 1.000, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim1$Ntotal, 2163)
    expect_equal(glmSLMA.res$output.summary$sim1$Nvalid, 1801)
    expect_equal(glmSLMA.res$output.summary$sim1$Nmissing, 362)
    expect_length(glmSLMA.res$output.summary$sim2, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim2$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim2$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim2$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim2$aic, Inf, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$iter, 4)
    expect_equal(glmSLMA.res$output.summary$sim2$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim2$dispersion, 1.00, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim2$Ntotal, 3088)
    expect_equal(glmSLMA.res$output.summary$sim2$Nvalid, 2526)
    expect_equal(glmSLMA.res$output.summary$sim2$Nmissing, 562)
    expect_length(glmSLMA.res$output.summary$sim3, 29)
    expect_s3_class(glmSLMA.res$output.summary$sim3$family, "family")
    expect_true(is.matrix(glmSLMA.res$output.summary$sim3$coefficients))
    expect_equal(glmSLMA.res$output.summary$sim3$rank, 2)
    expect_equal(glmSLMA.res$output.summary$sim3$aic, Inf, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$iter, 4)
    expect_equal(glmSLMA.res$output.summary$sim3$contrasts, NULL)
    expect_equal(glmSLMA.res$output.summary$sim3$dispersion, 1.00, tolerance = 0.001)
    expect_equal(glmSLMA.res$output.summary$sim3$Ntotal, 4128)
    expect_equal(glmSLMA.res$output.summary$sim3$Nvalid, 3473)
    expect_equal(glmSLMA.res$output.summary$sim3$Nmissing, 655)
    ds_expect_variables(c("D", "new.glm.obj", "glmSLMA_1.newobj", "glmSLMA_2.newobj", "glmSLMA_3.newobj",
                          "str.medi.lpd", "num.medi.lpd", "str.gender", "num.gender", "str.dis.diab", "num.dis.diab"))
})

test_that("glmSLMA returns the full list without pooled estimates when not combining", {
    glmSLMA.res <- ds.glmSLMA('D$LAB_TSC~D$LAB_TRIG', family="gaussian", combine.with.metafor=FALSE)

    expect_equal(names(glmSLMA.res), c("output.summary", "num.valid.studies", "betamatrix.all", "sematrix.all",
                                       "betamatrix.valid", "sematrix.valid", "SLMA.pooled.ests.matrix", "SLMA.heterogeneity"))
    expect_equal(names(glmSLMA.res$output.summary), c("sim1", "sim2", "sim3"))
    expect_equal(glmSLMA.res$num.valid.studies, 3)
    expect_null(glmSLMA.res$SLMA.pooled.ests.matrix)
    expect_null(glmSLMA.res$SLMA.heterogeneity)
})

test_that("glmSLMA with one server keeps the term names", {
    glmSLMA.res <- ds.glmSLMA('D$LAB_TSC~D$LAB_TRIG', family="gaussian", datasources=ds.test_env$connections[1])

    expect_equal(rownames(glmSLMA.res$SLMA.pooled.ests.matrix), c("(Intercept)", "D$LAB_TRIG"))
    expect_equal(rownames(glmSLMA.res$betamatrix.valid), c("(Intercept)", "D$LAB_TRIG"))
    expect_equal(dim(glmSLMA.res$betamatrix.valid), c(2, 1))
    expect_equal(colnames(glmSLMA.res$betamatrix.valid), "betas sim1")
    expect_equal(unique(glmSLMA.res$SLMA.heterogeneity$coefficient), c("(Intercept)", "D$LAB_TRIG"))
    expect_true(all(glmSLMA.res$SLMA.heterogeneity$k == 1))
    expect_equal(glmSLMA.res$SLMA.heterogeneity$Q, rep(0, 6))
})

test_that("glmSLMA keeps the term names when study 1 fails the disclosure checks", {
    ds.assign(toAssign = "D", newobj = "D.small", datasources = ds.test_env$connections[2:3])
    ds.dataFrameSubset(df.name = "D", V1.name = "D$LAB_TSC", V2.name = "9.5", Boolean.operator = ">",
                       keep.NAs = FALSE, newobj = "D.small", datasources = ds.test_env$connections[1])

    glmSLMA.res <- ds.glmSLMA('LAB_TSC~LAB_TRIG', family="gaussian", dataName = "D.small")

    expect_equal(glmSLMA.res$num.valid.studies, 2)
    expect_equal(names(glmSLMA.res$output.summary), c("sim1", "sim2", "sim3"))
    expect_equal(colnames(glmSLMA.res$betamatrix.valid), c("betas sim2", "betas sim3"))
    expect_true(all(is.na(glmSLMA.res$betamatrix.all[, "betas sim1"])))
    expect_equal(rownames(glmSLMA.res$betamatrix.all), c("(Intercept)", "LAB_TRIG"))
    expect_equal(rownames(glmSLMA.res$SLMA.pooled.ests.matrix), c("(Intercept)", "LAB_TRIG"))
    expect_equal(unique(glmSLMA.res$SLMA.heterogeneity$coefficient), c("(Intercept)", "LAB_TRIG"))
    expect_true(all(glmSLMA.res$SLMA.heterogeneity$k == 2))

    ds.rm("D.small")
})

test_that("fails if the object does not exist", {
    expect_error(
        ds.glmSLMA(formula = "LAB_TSC~LAB_TRIG", family = "gaussian", dataName = "nonexistent_object"),
        "There are some DataSHIELD errors, list them with datashield.errors()",
        fixed = TRUE
    )

    res.errors <- DSI::datashield.errors()
    for (study.errors in res.errors) {
        expect_match(study.errors, "The server-side object 'nonexistent_object' does not exist")
    }
})

test_that("fails if the object is the wrong type", {
    expect_error(
        ds.glmSLMA(formula = "LAB_TSC~LAB_TRIG", family = "gaussian", dataName = "D$LAB_TSC"),
        "There are some DataSHIELD errors, list them with datashield.errors()",
        fixed = TRUE
    )

    res.errors <- DSI::datashield.errors()
    for (study.errors in res.errors) {
        expect_match(study.errors, "The server-side object must be of type data.frame or list. 'D$LAB_TSC' is type numeric.", fixed = TRUE)
    }
})

#
# Done
#

# context("ds.glmSLMA::smk::shutdown")

test_that("shutdown", {
    ds_expect_variables(c("D", "new.glm.obj", "glmSLMA_1.newobj", "glmSLMA_2.newobj", "glmSLMA_3.newobj", "num.medi.lpd", "num.dis.diab", "num.gender", "str.medi.lpd", "str.dis.diab", "str.gender"))

})

disconnect.studies.dataset.cnsim()

# context("ds.glmSLMA::smk::done")
