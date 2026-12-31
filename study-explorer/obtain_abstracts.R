## Get all the metadata files
get_metadata_files <-
    function(projects,
    recount3_url = getOption("recount3_url", "http://duffel.rail.bio/recount3")) {
        do.call(rbind, apply(projects, 1, function(x) {
            x <-
                locate_url(
                    project = x[["project"]],
                    project_home = x[["project_home"]],
                    type = "metadata",
                    organism = x[["organism"]],
                    recount3_url = recount3_url
                )
            res <- data.frame(t(x))
            colnames(res) <-
                gsub("\\..*", "", sub("^[^.]+\\.", "", colnames(res)))

            colnames(res)[colnames(res) %in% unique(projects$file_source)] <-
                "project_meta"
            return(res)
        }))
    }

## Get all the project descriptions
get_proj_desc <-
    function(projects, metadata_files, bfc = recount3_cache()) {
        ## Using BiocParallel::bplapply instead of purrr::map fails
        ## likely due to some interaction with BiocFileCache.
        purrr::map(seq_len(nrow(projects)), function(i) {
            x <- projects[i, ]
            if (x[["file_source"]] != "sra") {
                return(data.frame(
                    "study_title" = x[["file_source"]],
                    "study_abstract" = x[["project"]]
                ))
            }

            x <-
                utils::read.delim(
                    file_retrieve(metadata_files[["project_meta"]][i], bfc = bfc, verbose = FALSE),
                    sep = "\t",
                    check.names = FALSE,
                    nrows = 1,
                    quote = "",
                    comment.char = ""
                )
            # x <- utils::read.delim(file_retrieve("http://duffel.rail.bio/recount3/human/data_sources/sra/metadata/18/SRP195118/sra.sra.SRP195118.MD.gz", bfc = bfc, verbose = FALSE), sep = "\t", check.names = FALSE, nrows = 1)
            ## A few projects have an empty metadata file or lack these columns
            if (nrow(x) == 0 ||
                !all(c("study_title", "study_abstract") %in% colnames(x))) {
                return(data.frame(
                    "study_title" = NA_character_,
                    "study_abstract" = NA_character_
                ))
            }
            x[, c("study_title", "study_abstract")]
        }) # , BPPARAM = BiocParallel::MulticoreParam(4))
    }

## The first version of projects_meta (January 2021) was made with the code
## below for human and mouse, which took about 12 hours to run:
##
## projects_human <- available_projects("human")
## meta_human <- get_metadata_files(projects_human)
## desc_human <- do.call(rbind, get_proj_desc(projects_human, meta_human))
## (and the same for mouse)
##
## Since then, it is updated by only looking up the projects that are new, and
## updating the number of samples of the others.
library("recount3")

## The lists of projects and samples come from the recount3 server. To prepare
## an update before the files are public, set RECOUNT3_PROJECTS_URL to a local
## folder with the homes_index files and the lists of samples
## (<organism>/data_sources/<source>/metadata/<source>.recount_project.MD.gz)
projects_url <- Sys.getenv(
    "RECOUNT3_PROJECTS_URL",
    getOption("recount3_url", "http://duffel.rail.bio/recount3")
)

## The samples without BigWig files, which don't have counts for the
## annotations added in December 2026 (GENCODE v50, RefSeq R202611 and
## GENCODE M25)
samples_without_bigwigs_file <- Sys.getenv(
    "SAMPLES_WITHOUT_BIGWIGS",
    "https://raw.githubusercontent.com/LieberInstitute/fix_counts_recount3_issue_62/devel/release/samples_without_new_counts.tsv.gz"
)

## Older versions of projects_meta lack these columns. All projects from the
## original recount3 release (human and mouse) have BigWig files as well as
## the recount_seq_qc and recount_pred metadata files.
load(here::here("study-explorer", "projects_meta.Rdata"))
if (!"has_bigwigs" %in% colnames(projects_meta)) {
    projects_meta$has_bigwigs <- TRUE
}
if (!"has_seq_qc_pred" %in% colnames(projects_meta)) {
    projects_meta$has_seq_qc_pred <- TRUE
}

## Not used anymore: the wrong counts were corrected in the December 2026
## update. n_bigwigs is calculated again below.
projects_meta$has_wrong_counts <- NULL
projects_meta$n_bigwigs <- NULL

## All the projects currently available from recount3
projects <- do.call(rbind, lapply(
    c("human", "mouse", "rat", "pig", "rabbit"),
    available_projects,
    recount3_url = projects_url
))
dim(projects)
# [1] 19005     6

## Find the new projects
project_key <- function(x) {
    paste(x$organism, x$project_home, x$project)
}
stopifnot(all(project_key(projects_meta) %in% project_key(projects)))

## Update the number of samples of the projects that we already had
n_samples <- as.integer(projects$n_samples)[
    match(project_key(projects_meta), project_key(projects))
]
table(n_samples - as.integer(projects_meta$n_samples))
projects_meta$n_samples <- n_samples
projects$n_samples <- as.integer(projects$n_samples)
projects_new <-
    projects[!project_key(projects) %in% project_key(projects_meta), ]
table(projects_new$organism, projects_new$file_source)
## In December 2026, only human LIBD DGGCL. Before that:
#
#          ANSWER_ALS ega LIBD sra TARGET_ALS
#   human           4   3    3 125          5
#   mouse           0   0    0  28          0
#   pig             0   0    0   2          0
#   rabbit          0   0    0   3          0
#   rat             0   0    0   1          0

## Get the title and abstract of the new sra projects. For the projects from
## other data sources, get_proj_desc() returns placeholders that are replaced
## below.
projects_new <- projects_new[order(projects_new$organism), ]
desc_new <- do.call(rbind, purrr::map(
    split(projects_new, projects_new$organism),
    function(x) {
        do.call(rbind, get_proj_desc(x, get_metadata_files(x)))
    }
))
projects_new <- cbind(
    projects_new,
    study_title = as.character(desc_new$study_title),
    study_abstract = as.character(desc_new$study_abstract)
)

## Add titles and abstracts for the data sources added after the original
## recount3 release
new_sources <- list(
    ANSWER_ALS = c(
        "Answer ALS",
        "RNA-seq data from Answer ALS. Check <https://www.answerals.org/> for more information on the Answer ALS project."
    ),
    TARGET_ALS = c(
        "Target ALS",
        "RNA-seq data from Target ALS. Check <https://www.targetals.org/> for more information on the Target ALS project."
    ),
    ega = c(
        "European Genome-phenome Archive (EGA)",
        "RNA-seq data from the European Genome-phenome Archive (EGA). Check <https://ega-archive.org/> for more information on EGA."
    ),
    LIBD = c(
        "Lieber Institute for Brain Development (LIBD)",
        "RNA-seq data from the Lieber Institute for Brain Development (LIBD). Check <https://www.libd.org/> for more information on LIBD."
    )
)
for (source in names(new_sources)) {
    i <- projects_new$file_source == source
    projects_new$study_title[i] <- paste0(
        new_sources[[source]][1], " data for: ", projects_new$project[i]
    )
    projects_new$study_abstract[i] <- new_sources[[source]][2]
}

## Check whether the new projects have BigWig files by looking up the one
## for the first sample of each project
samples <- do.call(rbind, lapply(
    c("human", "mouse", "rat", "pig", "rabbit"),
    available_samples,
    recount3_url = projects_url
))
projects_new$has_bigwigs <-
    purrr::map_lgl(seq_len(nrow(projects_new)), function(i) {
        x <- projects_new[i, ]
        sample <- subset(
            samples,
            project == x$project &
                project_home == x$project_home &
                organism == x$organism
        )$external_id[1]
        bw_url <- locate_url(
            project = x$project,
            project_home = x$project_home,
            type = "bw",
            organism = x$organism,
            sample = sample
        )
        res <- tryCatch(
            httr::HEAD(bw_url, httr::timeout(30)),
            error = function(e) NULL
        )
        !is.null(res) && httr::status_code(res) == 200
    })
table(projects_new$organism, projects_new$has_bigwigs)
#
#          FALSE TRUE
#   human    107   33
#   mouse     23    5
#   pig        0    2
#   rabbit     0    3
#   rat        0    1

## Check whether the new projects have the recount_seq_qc and recount_pred
## metadata files
url_exists <- function(url) {
    res <- tryCatch(
        httr::HEAD(url, httr::timeout(30)),
        error = function(e) NULL
    )
    !is.null(res) && httr::status_code(res) == 200
}
projects_new$has_seq_qc_pred <-
    purrr::map_lgl(seq_len(nrow(projects_new)), function(i) {
        x <- projects_new[i, ]
        meta_urls <- locate_url(
            project = x$project,
            project_home = x$project_home,
            type = "metadata",
            organism = x$organism
        )
        all(purrr::map_lgl(
            meta_urls[grep("recount_seq_qc|recount_pred", meta_urls)],
            url_exists
        ))
    })
table(projects_new$has_seq_qc_pred)
#
# FALSE
#   174

projects_meta <- rbind(
    projects_meta,
    projects_new[, colnames(projects_meta)]
)

## Number of samples with BigWig files, which are also the ones with counts for
## the annotations added in December 2026. It can be lower than n_samples: in
## ANSWER_ALS_V5, it's 452 of the 1,117 samples.
if (grepl("^https?://", samples_without_bigwigs_file)) {
    ## read.delim() can't read a compressed file from a URL
    local_f <- tempfile(fileext = ".tsv.gz")
    utils::download.file(samples_without_bigwigs_file, local_f, mode = "wb", quiet = TRUE)
    samples_without_bigwigs_file <- local_f
}
samples_without_bigwigs <- read.delim(
    samples_without_bigwigs_file,
    colClasses = "character"
)
samples_without_bigwigs$key <- paste(
    samples_without_bigwigs$organism,
    paste0("data_sources/", samples_without_bigwigs$source),
    samples_without_bigwigs$project
)
stopifnot(all(samples_without_bigwigs$key %in% project_key(projects_meta)))
projects_meta$n_bigwigs <- projects_meta$n_samples - tabulate(
    match(samples_without_bigwigs$key, project_key(projects_meta)),
    nbins = nrow(projects_meta)
)
stopifnot(all(projects_meta$n_bigwigs >= 0))
## The projects where the first sample has a BigWig file
table(first = projects_meta$has_bigwigs, any = projects_meta$n_bigwigs > 0)
projects_meta$has_bigwigs <- projects_meta$n_bigwigs > 0

## The samples without BigWig files of the projects where others have them
samples_without_bigwigs <- samples_without_bigwigs[
    samples_without_bigwigs$key %in%
        project_key(projects_meta)[projects_meta$has_bigwigs],
    c("organism", "source", "project", "external_id")
]
rownames(projects_meta) <- NULL
rownames(samples_without_bigwigs) <- NULL
dim(projects_meta)
# [1] 19005    11

## Add manually the abstract and titles for GTEx
projects_meta$study_title[projects_meta$file_source == "gtex"] <- paste(
    "GTEx v8 data for tissue:", tolower(gsub("_", " ", projects_meta$project[projects_meta$file_source == "gtex"]))
)
projects_meta$study_abstract[projects_meta$file_source == "gtex"] <- "The Genotype-Tissue Expression (GTEx) project is an ongoing effort to build a comprehensive public resource to study tissue-specific gene expression and regulation. Samples were collected from 54 non-diseased tissue sites across nearly 1000 individuals, primarily for molecular assays including WGS, WES, and RNA-Seq. Remaining samples are available from the GTEx Biobank. The GTEx Portal provides open access to data including gene expression, QTLs, and histology images. Check <https://gtexportal.org/> for more information on the GTEx project."

## Add manually the abstract and titles for TCGA
projects_meta$study_title[projects_meta$file_source == "tcga"] <- paste(
    "TCGA data for tissue:", projects_meta$project[projects_meta$file_source == "tcga"]
)
projects_meta$study_abstract[projects_meta$file_source == "tcga"] <- "The Cancer Genome Atlas (TCGA), a landmark cancer genomics program, molecularly characterized over 20,000 primary cancer and matched normal samples spanning 33 cancer types. This joint effort between the National Cancer Institute and the National Human Genome Research Institute began in 2006, bringing together researchers from diverse disciplines and multiple institutions. Check <https://www.cancer.gov/about-nci/organization/ccg/research/structural-genomics/tcga> for more information on the TCGA project."

save(projects_meta, samples_without_bigwigs,
    file = here::here("study-explorer", "projects_meta.Rdata")
)

options(width = 120)
sessioninfo::session_info()

# ─ Session info ───────────────────────────────────────────────────────────────────────────────────────────────────────
#  setting  value
#  version  R version 4.0.3 (2020-10-10)
#  os       macOS Big Sur 10.16
#  system   x86_64, darwin17.0
#  ui       RStudio
#  language (EN)
#  collate  en_US.UTF-8
#  ctype    en_US.UTF-8
#  tz       America/New_York
#  date     2021-01-25
#
# ─ Packages ───────────────────────────────────────────────────────────────────────────────────────────────────────────
#  !  package              * version  date       lib source
#     assertthat             0.2.1    2019-03-21 [1] CRAN (R 4.0.2)
#     Biobase              * 2.50.0   2020-10-27 [1] Bioconductor
#     BiocFileCache          1.14.0   2020-10-27 [1] Bioconductor
#     BiocGenerics         * 0.36.0   2020-10-27 [1] Bioconductor
#     BiocParallel           1.24.1   2020-11-06 [1] Bioconductor
#     Biostrings             2.58.0   2020-10-27 [1] Bioconductor
#     bit                    4.0.4    2020-08-04 [1] CRAN (R 4.0.2)
#     bit64                  4.0.5    2020-08-30 [1] CRAN (R 4.0.2)
#     bitops                 1.0-6    2013-08-17 [1] CRAN (R 4.0.2)
#     blob                   1.2.1    2020-01-20 [1] CRAN (R 4.0.2)
#     callr                  3.5.1    2020-10-13 [1] CRAN (R 4.0.2)
#     cli                    2.2.0    2020-11-20 [1] CRAN (R 4.0.2)
#     clisymbols             1.2.0    2017-05-21 [1] CRAN (R 4.0.2)
#     colorout               1.2-2    2020-11-03 [1] Github (jalvesaq/colorout@726d681)
#     crayon                 1.3.4    2017-09-16 [1] CRAN (R 4.0.2)
#     curl                   4.3      2019-12-02 [1] CRAN (R 4.0.1)
#     data.table             1.13.6   2020-12-30 [1] CRAN (R 4.0.2)
#     DBI                    1.1.0    2019-12-15 [1] CRAN (R 4.0.2)
#     dbplyr                 2.0.0    2020-11-03 [1] CRAN (R 4.0.3)
#     DelayedArray           0.16.0   2020-10-27 [1] Bioconductor
#     desc                   1.2.0    2018-05-01 [1] CRAN (R 4.0.2)
#     devtools             * 2.3.2    2020-09-18 [1] CRAN (R 4.0.2)
#     digest                 0.6.27   2020-10-24 [1] CRAN (R 4.0.2)
#     dplyr                  1.0.2    2020-08-18 [1] CRAN (R 4.0.2)
#     ellipsis               0.3.1    2020-05-15 [1] CRAN (R 4.0.2)
#     evaluate               0.14     2019-05-28 [1] CRAN (R 4.0.1)
#     fansi                  0.4.1    2020-01-08 [1] CRAN (R 4.0.2)
#     fs                     1.5.0    2020-07-31 [1] CRAN (R 4.0.2)
#     generics               0.1.0    2020-10-31 [1] CRAN (R 4.0.2)
#     GenomeInfoDb         * 1.26.2   2020-12-08 [1] Bioconductor
#     GenomeInfoDbData       1.2.4    2020-11-03 [1] Bioconductor
#     GenomicAlignments      1.26.0   2020-10-27 [1] Bioconductor
#     GenomicRanges        * 1.42.0   2020-10-27 [1] Bioconductor
#     glue                   1.4.2    2020-08-27 [1] CRAN (R 4.0.2)
#     here                   1.0.1    2020-12-13 [1] CRAN (R 4.0.3)
#     htmltools              0.5.0    2020-06-16 [1] CRAN (R 4.0.2)
#     httr                   1.4.2    2020-07-20 [1] CRAN (R 4.0.2)
#     IRanges              * 2.24.1   2020-12-12 [1] Bioconductor
#     knitr                  1.30     2020-09-22 [1] CRAN (R 4.0.2)
#     lattice                0.20-41  2020-04-02 [1] CRAN (R 4.0.3)
#     lifecycle              0.2.0    2020-03-06 [1] CRAN (R 4.0.2)
#     lubridate              1.7.9.2  2020-11-13 [1] CRAN (R 4.0.2)
#     magrittr               2.0.1    2020-11-17 [1] CRAN (R 4.0.2)
#     Matrix                 1.3-0    2020-12-22 [1] CRAN (R 4.0.2)
#     MatrixGenerics       * 1.2.0    2020-10-27 [1] Bioconductor
#     matrixStats          * 0.57.0   2020-09-25 [1] CRAN (R 4.0.2)
#     memoise                1.1.0    2017-04-21 [1] CRAN (R 4.0.2)
#     pillar                 1.4.7    2020-11-20 [1] CRAN (R 4.0.2)
#     pkgbuild               1.2.0    2020-12-15 [1] CRAN (R 4.0.3)
#     pkgconfig              2.0.3    2019-09-22 [1] CRAN (R 4.0.2)
#     pkgload                1.1.0    2020-05-29 [1] CRAN (R 4.0.2)
#     prettyunits            1.1.1    2020-01-24 [1] CRAN (R 4.0.2)
#     processx               3.4.5    2020-11-30 [1] CRAN (R 4.0.3)
#     prompt                 1.0.0    2020-12-18 [1] Github (gaborcsardi/prompt@b332c42)
#     ps                     1.5.0    2020-12-05 [1] CRAN (R 4.0.2)
#     purrr                  0.3.4    2020-04-17 [1] CRAN (R 4.0.2)
#     R.methodsS3            1.8.1    2020-08-26 [1] CRAN (R 4.0.2)
#     R.oo                   1.24.0   2020-08-26 [1] CRAN (R 4.0.2)
#     R.utils                2.10.1   2020-08-26 [1] CRAN (R 4.0.2)
#     R6                     2.5.0    2020-10-28 [1] CRAN (R 4.0.2)
#     rappdirs               0.3.1    2016-03-28 [1] CRAN (R 4.0.2)
#     Rcpp                   1.0.5    2020-07-06 [1] CRAN (R 4.0.2)
#     RCurl                  1.98-1.2 2020-04-18 [1] CRAN (R 4.0.2)
#  VP recount3             * 1.1.2    2020-11-04 [?] Bioconductor
#     remotes                2.2.0    2020-07-21 [1] CRAN (R 4.0.2)
#     rlang                  0.4.10   2020-12-30 [1] CRAN (R 4.0.2)
#     rmarkdown              2.6      2020-12-14 [1] CRAN (R 4.0.3)
#     rprojroot              2.0.2    2020-11-15 [1] CRAN (R 4.0.2)
#     Rsamtools              2.6.0    2020-10-27 [1] Bioconductor
#     RSQLite                2.2.1    2020-09-30 [1] CRAN (R 4.0.2)
#     rsthemes               0.1.0    2020-11-03 [1] Github (gadenbuie/rsthemes@6391fe5)
#     rstudioapi             0.13     2020-11-12 [1] CRAN (R 4.0.2)
#     rtracklayer            1.50.0   2020-10-27 [1] Bioconductor
#     S4Vectors            * 0.28.1   2020-12-09 [1] Bioconductor
#     sessioninfo            1.1.1    2018-11-05 [1] CRAN (R 4.0.2)
#     SummarizedExperiment * 1.20.0   2020-10-27 [1] Bioconductor
#     suncalc                0.5.0    2019-04-03 [1] CRAN (R 4.0.2)
#     testthat             * 3.0.1    2020-12-17 [1] CRAN (R 4.0.3)
#     tibble                 3.0.4    2020-10-12 [1] CRAN (R 4.0.2)
#     tidyselect             1.1.0    2020-05-11 [1] CRAN (R 4.0.2)
#     usethis              * 2.0.0    2020-12-10 [1] CRAN (R 4.0.2)
#     vctrs                  0.3.6    2020-12-17 [1] CRAN (R 4.0.3)
#     withr                  2.3.0    2020-09-22 [1] CRAN (R 4.0.2)
#     xfun                   0.19     2020-10-30 [1] CRAN (R 4.0.2)
#     XML                    3.99-0.5 2020-07-23 [1] CRAN (R 4.0.2)
#     XVector                0.30.0   2020-10-28 [1] Bioconductor
#     yaml                   2.2.1    2020-02-01 [1] CRAN (R 4.0.2)
#     zlibbioc               1.36.0   2020-10-28 [1] Bioconductor
#
# [1] /Library/Frameworks/R.framework/Versions/4.0/Resources/library
#
#  V ── Loaded and on-disk version mismatch.
#  P ── Loaded and on-disk path mismatch.
