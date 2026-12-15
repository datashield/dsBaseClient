
#
# Set up
#

# context("ds.date::perf::setup")
connect.studies.dataset.cnsim(list("LAB_TSC"))
ds.make("(D$LAB_TSC*0)+2020", "year.start")
ds.make("(D$LAB_TSC*0)+3", "month.v")
ds.make("(D$LAB_TSC*0)+15", "day.v")

#
# Tests
#

# context("ds.date::perf:0")
test_that("combine - performance", {
    .durationSec  <- perf.testduration()
    .count        <- 0
    .start.time   <- Sys.time()
    .current.time <- .start.time

    while (difftime(.current.time, .start.time, units = "secs")[[1]] < .durationSec) {
        ds.date(c("year.start", "month.v", "day.v"), type = "makedate", newobj = "date.start")

        .count <- .count + 1
        .current.time <- Sys.time()
    }

    .current.rate   <- .count / (difftime(.current.time, .start.time, units = "secs")[[1]])
    .reference.rate <- perf.reference.rate("ds.date::perf:0")
    if (any(length(.reference.rate) == 0) || any(is.null(.reference.rate))) {
        print(paste("ds.date::perf:0 ", .current.rate, 0.5, 2.0))
        perf.reference.save("ds.date::perf:0", .current.rate, 0.5, 2.0)
    } else {
        print(paste("ds.date::perf:0 ", format(.current.rate, digits = 8), ", ", format(100.0 * .current.rate / .reference.rate, digits = 4), "%", sep = ''))
    }

    .reference.rate            <- perf.reference.rate("ds.date::perf:0")
    .reference.tolerance.lower <- perf.reference.tolerance.lower("ds.date::perf:0")
    .reference.tolerance.upper <- perf.reference.tolerance.upper("ds.date::perf:0")

    expect_gt(.current.rate, .reference.rate * .reference.tolerance.lower, label = "Observed rate", expected.label = "lower threshold on rate")
    expect_lt(.current.rate, .reference.rate * .reference.tolerance.upper, label = "Observed rate", expected.label = "upper threshold on rate")
})

#
# Done
#

# context("ds.date::perf::shutdown")
disconnect.studies.dataset.cnsim()
# context("ds.date::perf::done")
