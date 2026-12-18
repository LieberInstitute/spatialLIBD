#' Spatial registration: pseudobulk
#'
#' Pseudo-bulk the gene expression, filter lowly-expressed genes, and normalize.
#' This is the first step for spatial registration and for statistical modeling.
#'
#' @param sce A
#' [SingleCellExperiment-class][SingleCellExperiment::SingleCellExperiment-class]
#' object or one that inherits its properties.
#' @param var_registration A `character(1)` specifying the `colData(sce)`
#' variable of interest against which will be used for computing the relevant
#' statistics. This should be a categorical variable, with all categories
#' syntaticly valid (could be used as an R variable, no special characters or
#' leading numbers), ex. 'L1.2', 'celltype2' not 'L1/2' or '2'.
#' @param var_sample_id A `character(1)` specifying the `colData(sce)` variable
#' with the sample ID.
#' @param covars A `character()` with names of sample-level covariates.
#' @param pseudobulk_rds_file A `character(1)` specifying the path for saving
#' an RDS file with the pseudo-bulked object. It's useful to specify this since
#' pseudo-bulking can take hours to run on large datasets.
#' @param min_ncells An `integer(1)` greater than 0 specifying the minimum
#' number of cells (for scRNA-seq) or spots (for spatial) that are combined
#' when pseudo-bulking. Pseudo-bulked samples with less than `min_ncells` on
#' `sce_pseudo$ncells` will be dropped.
#' @param filter_expr A `logical(1)` specifying whether to filter pseudobulked
#' counts with `edgeR::filterByExpr`. Defaults to `TRUE`, filtering is recommended for
#' spatail registratrion workflow.
#' @param mito_gene An optional `logical()` vector indicating which genes are
#' mitochondrial, used to calculate pseudo bulked mitochondrial expression rate
#' `expr_chrM` and `pseudo_expr_chrM`. The length has to match the `nrow(sce)`.
#'
#' @return A pseudo-bulked [SingleCellExperiment-class][SingleCellExperiment::SingleCellExperiment-class] object. The `logcounts()` assay are `log2-CPM`
#' values calculated with `edgeR::cpm(log = TRUE)`. See
#' <https://github.com/LieberInstitute/spatialLIBD/issues/106> and
#' <https://support.bioconductor.org/p/9161754> for more details about the
#' math behind `scuttle::logNormFactors()`, `edgeR::cpm()`, and their
#' differences.
#' @importFrom SingleCellExperiment logcounts
#' @importFrom scrapper aggregateAcrossCells
#' @importFrom edgeR filterByExpr calcNormFactors
#' @importFrom SpatialExperiment "spatialCoords<-"
#' @export
#' @family spatial registration and statistical modeling functions
#'
#' @examples
#' ## Ensure reproducibility of example data
#' set.seed(20220907)
#'
#' ## Generate example data
#' sce <- scuttle::mockSCE()
#'
#' ## Add some sample IDs
#' sce$sample_id <- sample(LETTERS[1:5], ncol(sce), replace = TRUE)
#'
#' ## Add a sample-level covariate: age
#' ages <- rnorm(5, mean = 20, sd = 4)
#' names(ages) <- LETTERS[1:5]
#' sce$age <- ages[sce$sample_id]
#'
#' ## Add gene-level information
#' rowData(sce)$gene_id <- paste0("ENSG", seq_len(nrow(sce)))
#' rowData(sce)$gene_name <- paste0("gene", seq_len(nrow(sce)))
#'
#' ## Pseudo-bulk by Cell Cycle
#' sce_pseudo <- registration_pseudobulk(
#'     sce,
#'     var_registration = "Cell_Cycle",
#'     var_sample_id = "sample_id",
#'     covars = c("age"),
#'     min_ncells = NULL
#' )
#' colData(sce_pseudo)
#' rowData(sce_pseudo)
registration_pseudobulk <-
    function(
        sce,
        var_registration,
        var_sample_id,
        covars = NULL,
        min_ncells = 10,
        pseudobulk_rds_file = NULL,
        filter_expr = TRUE,
        mito_gene = NULL
    ) {
        ## Check that inputs are correct
        stopifnot(is(sce, "SingleCellExperiment"))
        stopifnot(var_registration %in% colnames(colData(sce)))
        stopifnot(var_sample_id %in% colnames(colData(sce)))
        stopifnot(all(
            !c("registration_sample_id", "registration_variable") %in%
                colnames(colData(sce))
        ))

        ## Avoid any incorrect inputs that are otherwise hard to detect
        stopifnot(!var_registration %in% covars)
        stopifnot(!var_sample_id %in% covars)
        stopifnot(var_registration != var_sample_id)

        ## create var_registration col
        sce$var_registration <- sce[[var_registration]]

        ## Check that the values in the registration variable are numeric
        if (is.numeric(sce[["var_registration"]])) {
            cli::cli_warn(
                "{.arg var_registration} {.val {var_registration}} is numeric,
                converting it to a categorical vector."
            )
        }

        ## check for Non-Syntactic variables - convert with make.names & warn
        uniq_var_regis <- unique(sce[["var_registration"]])
        syntatic <- grepl(
            "^((([[:alpha:]]|[.][._[:alpha:]])[._[:alnum:]]*)|[.])$",
            uniq_var_regis
        )
        if (!all(syntatic)) {
            non_syntactic <- uniq_var_regis[!syntatic]
            cli::cli_warn(c(
                "{.arg var_registration} {.val {var_registration}} contains
                non-syntactic values: {.val {non_syntactic}}.",
                "i" = "Converting them to: {.val {make.names(non_syntactic)}}."
            ))
            sce[["var_registration"]] <- make.names(sce[["var_registration"]])
        }

        ## Pseudo-bulk across var_registration and var_sample_id
        # message(Sys.time(), " make pseudobulk object")
        # ## I think this needs counts assay
        # sce_pseudo <- scrapper::aggregateAcrossCells(
        #     sce,
        #     DataFrame(
        #         registration_variable = sce[["var_registration"]],
        #         registration_sample_id = sce[[var_sample_id]]
        #     )
        # )
        # colnames(sce_pseudo) <-
        #     paste0(
        #         sce_pseudo$registration_sample_id,
        #         "_",
        #         sce_pseudo$registration_variable
        #     )

        ## Pseudo-bulk across var_registration and var_sample_id
        cli::cli_inform(c("i" = "{format(Sys.time())} make pseudobulk object"))
        
        ## scrapper::aggregateAcrossCells() operates on the count matrix
        ## and returns a list rather than a SingleCellExperiment.
        ## scrapper aggregates the count matrix and returns a list
        agg <- scrapper::aggregateAcrossCells(counts(sce),
            DataFrame(
                registration_variable = sce[["var_registration"]],
                registration_sample_id = sce[[var_sample_id]]
            ))
        
        ## Start with the original colData structure.
        ## Each pseudo-bulk column corresponds to one combination
        ## of registration variable and sample ID.
        group_index <- agg$index
        
        pseudo_coldata <- DataFrame(row.names = seq_len(nrow(agg$combinations)))
        
        ## Reproduce scuttle's behavior of retaining colData values
        ## that are constant within each pseudo-bulk group.
        for (col_i in colnames(colData(sce))) {
            ## var_registration is a temporary column and is replaced
            ## by registration_variable below.
            if (col_i == "var_registration") {
                next
            }
            
            values <- sce[[col_i]]
            
            ## Determine the value for each pseudo-bulk group.
            grouped_values <- lapply(seq_len(nrow(agg$combinations)), function(i) {
                vals <- values[group_index == i]
                
                ## Remove NAs when determining whether there is
                ## a unique value.
                non_na <- vals[!is.na(vals)]
                unique_vals <- unique(non_na)
                
                if (length(unique_vals) == 1L) {
                    unique_vals
                } else {
                    NA
                }
            })
            
            ## Preserve the type/class of the original colData column.
            if (is.factor(values)) {
                pseudo_coldata[[col_i]] <- factor(vapply(grouped_values, function(x) {
                    if (length(x) == 1L && !is.na(x)) {
                        as.character(x)
                    } else {
                        NA_character_
                    }
                }, character(1)),
                    levels = levels(values))
                
            } else if (is.character(values)) {
                pseudo_coldata[[col_i]] <- vapply(grouped_values, function(x) {
                    if (length(x) == 1L) {
                        as.character(x)
                    } else {
                        NA_character_
                    }
                }, character(1))
                
            } else if (is.integer(values)) {
                pseudo_coldata[[col_i]] <- vapply(grouped_values, function(x) {
                    if (length(x) == 1L) {
                        as.integer(x)
                    } else {
                        NA_integer_
                    }
                }, integer(1))
                
            } else if (is.numeric(values)) {
                pseudo_coldata[[col_i]] <- vapply(grouped_values, function(x) {
                    if (length(x) == 1L) {
                        as.numeric(x)
                    } else {
                        NA_real_
                    }
                }, numeric(1))
                
            } else if (is.logical(values)) {
                pseudo_coldata[[col_i]] <- vapply(grouped_values, function(x) {
                    if (length(x) == 1L) {
                        as.logical(x)
                    } else {
                        NA
                    }
                }, logical(1))
                
            } else {
                ## Fallback for other vector-like colData types
                pseudo_coldata[[col_i]] <- values[match(seq_len(nrow(agg$combinations)), group_index)]
            }
        }
        
        ## Add the grouping variables generated by scrapper.
        pseudo_coldata$registration_variable <-
            agg$combinations$registration_variable
        
        pseudo_coldata$registration_sample_id <-
            agg$combinations$registration_sample_id
        
        ## Number of cells contributing to each pseudo-bulk sample.
        pseudo_coldata$ncells <- agg$counts
        
        ## Construct the pseudobulk SingleCellExperiment.
        sce_pseudo <- SingleCellExperiment(
            assays = list(counts = agg$sums),
            rowData = rowData(sce),
            colData = pseudo_coldata
        )
        
        ## Use the same pseudobulk column names as the original implementation.
        colnames(sce_pseudo) <-
            paste0(sce_pseudo$registration_sample_id,
                "_",
                sce_pseudo$registration_variable)
        
        ## rm sce_pseudo$var_registration - redundant with registration variable
        sce_pseudo$var_registration <- NULL

        ## Check that the covariates are present
        if (!is.null(covars)) {
            for (covariate_i in covars) {
                if (sum(is.na(sce_pseudo[[covariate_i]])) == ncol(sce_pseudo)) {
                    cli::cli_abort(c(
                        "Covariate {.val {covariate_i}} has all NAs after
                        pseudo-bulking.",
                        "i" = "Might be due to not being a sample-level
                        covariate."
                    ))
                }
            }
        }

        ## Drop pseudo-bulked samples that had low initial contribution
        ## of raw-samples. That is, pseudo-bulked samples that are not
        ## benefiting from the pseudo-bulking process to obtain higher counts.
        if (!is.null(min_ncells)) {
            cli::cli_inform(c(
                "i" = "{format(Sys.time())} dropping
                {sum(sce_pseudo$ncells < min_ncells)} pseudo-bulked samples
                that are below {.arg min_ncells}."
            ))
            sce_pseudo <- sce_pseudo[, sce_pseudo$ncells >= min_ncells]
        }

        if (is.factor(sce_pseudo$registration_variable)) {
            ## Drop unused var_registration levels if we had to drop some due
            ## to min_ncells
            sce_pseudo$registration_variable <- droplevels(
                sce_pseudo$registration_variable
            )
        }

        ## compute pseudo QC metrics
        sce_pseudo$pseudo_sum_umi <- colSums(counts(sce_pseudo))

        ## if mitochondrial genes are indicated, calculate pseudo mito rate
        if (!is.null(mito_gene)) {
            if (length(mito_gene) == nrow(sce_pseudo)) {
                sce_pseudo$pseudo_expr_chrM <- colSums(counts(sce_pseudo)[
                    mito_gene,
                    ,
                    drop = FALSE
                ])
                sce_pseudo$pseudo_expr_chrM_ratio <- sce_pseudo$pseudo_expr_chrM /
                    sce_pseudo$pseudo_sum_umi
            } else {
                cli::cli_warn(c(
                    "Unable to compute the {.field pseudo_expr_chrM} metrics.",
                    "x" = "{.code length(mito_gene)} is {length(mito_gene)} but
                    {.code nrow(sce_pseudo)} is {nrow(sce_pseudo)}."
                ))
            }
        }

        ## Drop lowly-expressed genes
        if (filter_expr) {
            cli::cli_inform(c("i" = "{format(Sys.time())} drop lowly expressed genes"))
            keep_expr <-
                edgeR::filterByExpr(
                    sce_pseudo,
                    group = sce_pseudo$registration_variable
                )
            sce_pseudo <- sce_pseudo[which(keep_expr), ]
        }

        ## Compute the logcounts
        cli::cli_inform(c("i" = "{format(Sys.time())} normalize expression"))
        logcounts(sce_pseudo) <-
            edgeR::cpm(
                edgeR::calcNormFactors(sce_pseudo),
                log = TRUE,
                prior.count = 1
            )

        if (is(sce_pseudo, "SpatialExperiment")) {
            ## Drop things we don't need
            spatialCoords(sce_pseudo) <- NULL
            imgData(sce_pseudo) <- NULL
        }

        ## if gene_name and gene_id cols are available add gene_search to rowData
        if (all(c("gene_name", "gene_id") %in% colnames(rowData(sce_pseudo)))) {
            rowData(sce_pseudo)$gene_search <- paste0(
                rowData(sce_pseudo)$gene_name,
                "; ",
                rowData(sce_pseudo)$gene_id
            )
        }

        if (!is.null(pseudobulk_rds_file)) {
            cli::cli_inform(c(
                "i" = "{format(Sys.time())} saving {.arg sce_pseudo} to
                {.path {pseudobulk_rds_file}}"
            ))
            saveRDS(sce_pseudo, file = pseudobulk_rds_file)
        }

        ## Done!
        return(sce_pseudo)
    }
