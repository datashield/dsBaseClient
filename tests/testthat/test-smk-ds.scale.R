#
# Set up
#

connect.studies.dataset.cnsim(list("LAB_TSC"))

test_that("setup", {
    ds_expect_variables(c("D"))
})

#
# Tests
#

test_that("scales a column into a new object", {
    expect_no_error(ds.scale("D$LAB_TSC", newobj = "tsc.scaled"))

    res.class <- ds.class("tsc.scaled")
    expect_equal(res.class$sim1, "numeric")
    expect_equal(res.class$sim2, "numeric")
    expect_equal(res.class$sim3, "numeric")

    res.mean <- ds.mean("tsc.scaled", type = "split")
    expect_equal(as.numeric(res.mean$Mean.by.Study[1:3]), c(0, 0, 0), tolerance = 1e-8)
})

test_that("scales a vector into a new object", {
    ds.make("D$LAB_TSC", "tsc.vector")
    expect_no_error(ds.scale("tsc.vector", newobj = "tsc.vector.scaled"))

    res.mean <- ds.mean("tsc.vector.scaled", type = "split")
    expect_equal(as.numeric(res.mean$Mean.by.Study[1:3]), c(0, 0, 0), tolerance = 1e-8)
})

test_that("adds the result as a column of the data frame", {
    expect_no_error(ds.scale("D$LAB_TSC", add.column = TRUE, newobj = "LAB_TSC_SCALED"))

    res.colnames <- ds.colnames("D")
    expect_true("LAB_TSC_SCALED" %in% res.colnames$sim1)
    expect_true("LAB_TSC_SCALED" %in% res.colnames$sim2)
    expect_true("LAB_TSC_SCALED" %in% res.colnames$sim3)
})

test_that("fails if add.column is TRUE and x is not a column", {
    expect_error(
        ds.scale("tsc.vector", add.column = TRUE, newobj = "not.added"),
        "is not a column",
        fixed = TRUE
    )
})

test_that("fails if x is not provided", {
    expect_error(ds.scale(), "must be an object name or column name", fixed = TRUE)
})

test_that("fails if the object does not exist", {
    expect_error(
        ds.scale("nonexistent_object", newobj = "not.created"),
        "There are some DataSHIELD errors, list them with datashield.errors()",
        fixed = TRUE
    )

    res.errors <- DSI::datashield.errors()
    for (study.errors in res.errors) {
        expect_match(study.errors, "The server-side object 'nonexistent_object' does not exist")
    }
})

#
# Done
#

test_that("shutdown", {
    ds_expect_variables(c("D", "tsc.scaled", "tsc.vector", "tsc.vector.scaled"))
})

disconnect.studies.dataset.cnsim()
