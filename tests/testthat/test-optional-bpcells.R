test_that("app input entry points explain how to install optional BPCells", {
    if (requireNamespace("BPCells", quietly = TRUE) &&
        utils::packageVersion("BPCells") >= "0.3.1") {
        skip("Requires BPCells to be missing or older than 0.3.1")
    }
    path <- tempfile("missing-bpcells-")
    message <- paste0("requires the optional package BPCells ",
        "\\(>= 0\\.3\\.1\\).*install.packages.*https://bnprks.r-universe.dev")
    expect_error(prepare_app_inputs(stop("spe was evaluated"), path),
        paste0("prepare_app_inputs\\(\\) ", message))
    expect_false(file.exists(path))
    expect_error(open_app_dataset(stop("path was evaluated")),
        paste0("open_app_dataset\\(\\) ", message))
})
