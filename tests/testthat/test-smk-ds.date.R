#
# Set up
#

connect.studies.dataset.cnsim(list("LAB_TSC"))

ds.make("(D$LAB_TSC*0)+2020", "year.start")
ds.make("(D$LAB_TSC*0)+2023", "year.end")
ds.make("(D$LAB_TSC*0)+3", "month.v")
ds.make("(D$LAB_TSC*0)+15", "day.v")

test_that("setup", {
    ds_expect_variables(c("D", "year.start", "year.end", "month.v", "day.v"))
})

#
# Tests
#

test_that("makedate combines year, month and day into a date", {
    expect_no_error(ds.date(c("year.start", "month.v", "day.v"), type = "makedate", newobj = "date.start"))
    expect_no_error(ds.date(c("year.end", "month.v", "day.v"), type = "makedate", newobj = "date.end"))

    res.class <- ds.class("date.start")
    expect_equal(res.class$sim1, "Date")
    expect_equal(res.class$sim2, "Date")
    expect_equal(res.class$sim3, "Date")
})

test_that("extractdate returns the requested component", {
    expect_no_error(ds.date("date.start", type = "extractdate", unit = "years", newobj = "year.extracted"))

    res.mean <- ds.mean("year.extracted", type = "split")
    expect_equal(as.numeric(res.mean$Mean.by.Study[1:3]), c(2020, 2020, 2020))
})

test_that("type defaults to extractdate", {
    expect_no_error(ds.date("date.start", unit = "months", newobj = "month.extracted"))

    res.mean <- ds.mean("month.extracted", type = "split")
    expect_equal(as.numeric(res.mean$Mean.by.Study[1:3]), c(3, 3, 3))
})

test_that("fails if type is not a known operation", {
    expect_error(ds.date("date.start", type = "addyears", newobj = "not.created"), "should be one of")
})

test_that("timebetween counts whole units between two dates", {
    expect_no_error(ds.date(c("date.start", "date.end"), type = "timebetween", unit = "years", newobj = "years.between"))

    res.mean <- ds.mean("years.between", type = "split")
    expect_equal(as.numeric(res.mean$Mean.by.Study[1:3]), c(3, 3, 3))
})

test_that("adds the result as a column of the data frame", {
    ds.dataFrame(c("year.start", "month.v", "day.v"), newobj = "dates.df")
    expect_no_error(ds.date(c("dates.df$year.start", "dates.df$month.v", "dates.df$day.v"),
                            type = "makedate", add.column = TRUE, newobj = "date.col"))

    res.colnames <- ds.colnames("dates.df")
    expect_true("date.col" %in% res.colnames$sim1)
    expect_true("date.col" %in% res.colnames$sim2)
    expect_true("date.col" %in% res.colnames$sim3)
})

test_that("fails if add.column is TRUE and no element of x is a column", {
    expect_error(
        ds.date(c("year.start", "month.v", "day.v"), type = "makedate", add.column = TRUE, newobj = "not.added"),
        "at least one element must be a column",
        fixed = TRUE
    )
})

test_that("fails if x has the wrong length for the type", {
    expect_error(
        ds.date(c("year.start", "month.v"), type = "makedate", newobj = "not.created"),
        "must be a character vector of length 3",
        fixed = TRUE
    )
})

test_that("fails if x is not provided", {
    expect_error(ds.date(type = "makedate"), "must be an object name or column name", fixed = TRUE)
})

test_that("fails if the object does not exist", {
    expect_error(
        ds.date("nonexistent_object", type = "extractdate", newobj = "not.created"),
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
    ds_expect_variables(c("D", "year.start", "year.end", "month.v", "day.v", "date.start", "date.end",
                          "year.extracted", "month.extracted", "years.between", "dates.df"))
})

disconnect.studies.dataset.cnsim()
