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

test_that("rounds a column into a new object", {
    expect_no_error(ds.round("D$LAB_TSC", type = "round", digits = 0, newobj = "tsc.round"))

    res.class <- ds.class("tsc.round")
    expect_equal(res.class$sim1, "numeric")
    expect_equal(res.class$sim2, "numeric")
    expect_equal(res.class$sim3, "numeric")

    ds.make("D$LAB_TSC - tsc.round", "tsc.round.diff")
    res.mean <- ds.mean("tsc.round.diff", type = "split")
    expect_true(all(abs(as.numeric(res.mean$Mean.by.Study[1:3])) < 0.5))
})

test_that("floors a column into a new object", {
    expect_no_error(ds.round("D$LAB_TSC", type = "floor", newobj = "tsc.floor"))

    ds.make("D$LAB_TSC - tsc.floor", "tsc.floor.diff")
    res.mean <- ds.mean("tsc.floor.diff", type = "split")
    expect_true(all(as.numeric(res.mean$Mean.by.Study[1:3]) >= 0))
    expect_true(all(as.numeric(res.mean$Mean.by.Study[1:3]) < 1))
})

test_that("adds the result as a column of the data frame", {
    expect_no_error(ds.round("D$LAB_TSC", type = "ceiling", add.column = TRUE, newobj = "LAB_TSC_CEILING"))

    res.colnames <- ds.colnames("D")
    expect_true("LAB_TSC_CEILING" %in% res.colnames$sim1)
    expect_true("LAB_TSC_CEILING" %in% res.colnames$sim2)
    expect_true("LAB_TSC_CEILING" %in% res.colnames$sim3)
})

test_that("fails if add.column is TRUE and x is not a column", {
    expect_error(
        ds.round("tsc.round", add.column = TRUE, newobj = "not.added"),
        "is not a column",
        fixed = TRUE
    )
})

test_that("fails if x is not provided", {
    expect_error(ds.round(), "must be an object name or column name", fixed = TRUE)
})

test_that("fails if the object does not exist", {
    expect_error(
        ds.round("nonexistent_object", newobj = "not.created"),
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
    ds_expect_variables(c("D", "tsc.round", "tsc.round.diff", "tsc.floor", "tsc.floor.diff"))
})

disconnect.studies.dataset.cnsim()
