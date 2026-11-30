library("spatialLIBD")
library("markdown") ## due to a shinyapps.io bug

## Declare the optional app dependency so rsconnect includes it in deployment.
## open_app_dataset() below checks its version and gives installation instructions.
invisible(requireNamespace("BPCells", quietly = TRUE))

## spatialLIBD uses golem
options("golem.app.prod" = TRUE)

## You need this to enable shinyapps to install Bioconductor packages
options(repos = c(BPCells = "https://bnprks.r-universe.dev", BiocManager::repositories()))

## Load the data (all paths are relative to this script's location)
app_dataset <- open_app_dataset('app_inputs')
vars <- colnames(colData(app_dataset$spe))

## Deploy the website
run_app(
    app_dataset,
    sce_layer = NULL,
    modeling_results = NULL,
    sig_genes = NULL,
    title = "spatialLIBD: human lymph node by 10x Genomics",
    spe_discrete_vars = c(vars[grep("10x_", vars)], "ManualAnnotation"),
    spe_continuous_vars = c("sum_umi", "sum_gene", "expr_chrM", "expr_chrM_ratio"),
    default_cluster = "10x_graphclust",
    docs_path = "www"
)
