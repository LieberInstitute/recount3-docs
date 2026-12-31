## Check that everything that the December 2026 version of the study explorer
## needs is public. deploy.R runs it before deploying the app, and stops if
## anything is missing. It only reads small files and the headers of others.
##
## Usage: Rscript study-explorer/check_public.R
library("recount3")

## The files of the update. RELEASE_DIR can be the release folder of a local
## copy of the repository, while it's private.
release_dir <- Sys.getenv(
    "RELEASE_DIR",
    "https://raw.githubusercontent.com/LieberInstitute/fix_counts_recount3_issue_62/devel/release"
)
recount3_url <- "https://duffel.rail.bio/recount3"

checks <- list()
check <- function(what, expr) {
    res <- tryCatch(isTRUE(expr), error = function(e) {
        message("  ", conditionMessage(e))
        FALSE
    })
    message(if (res) "ok      " else "NOT YET ", what)
    checks[[what]] <<- res
}
## The status, size and ETag of each URL, 8 at a time. Tries again if there is
## no answer, but not if the file doesn't exist.
heads <- function(urls) {
    reqs <- lapply(urls, function(url) {
        httr2::request(url) |>
            httr2::req_method("HEAD") |>
            httr2::req_timeout(30) |>
            httr2::req_retry(max_tries = 3, retry_on_failure = TRUE) |>
            httr2::req_error(is_error = function(resp) FALSE)
    })
    resps <- httr2::req_perform_parallel(
        reqs,
        on_error = "continue",
        progress = FALSE,
        max_active = 8
    )
    do.call(rbind, lapply(resps, function(x) {
        if (inherits(x, "error")) {
            return(data.frame(status = NA, size = NA, etag = NA))
        }
        or_na <- function(x) if (is.null(x)) NA_character_ else x
        data.frame(
            status = httr2::resp_status(x),
            size = or_na(httr2::resp_header(x, "content-length")),
            etag = gsub('"', "", or_na(httr2::resp_header(x, "etag")))
        )
    }))
}
exists_url <- function(urls) {
    ok <- heads(urls)$status %in% 200
    if (!all(ok)) {
        message("  ", sum(!ok), " of ", length(ok), " missing, such as ", urls[!ok][1])
    }
    all(ok)
}

## recount3 --------------------------------------------------------------------
new_annotations <- list(human = c("gencode_v50", "refseq_r202611"), mouse = "gencode_v25")
check(
    "This R library has a recount3 with the new annotations",
    all(unlist(new_annotations) %in%
        unlist(lapply(names(new_annotations), annotation_options)))
)
## shinyapps.io installs recount3 from GitHub (the same commit) or Bioconductor
desc <- utils::packageDescription("recount3")
check(
    paste("shinyapps.io can install recount3", desc$Version),
    if (!is.null(desc$RemoteSha)) {
        exists_url(paste0(
            "https://api.github.com/repos/LieberInstitute/recount3/commits/",
            desc$RemoteSha
        ))
    } else {
        pkgs <- utils::available.packages(
            repos = BiocManager::repositories(),
            type = "source"
        )
        "recount3" %in% rownames(pkgs) &&
            pkgs["recount3", "Version"] == desc$Version
    }
)

## Corrected and new files -----------------------------------------------------
manifest <- local({
    f <- file.path(release_dir, "manifest.tsv.gz")
    if (grepl("^https?://", f)) {
        ## read.delim() can't read a compressed file from a URL
        local_f <- tempfile(fileext = ".tsv.gz")
        utils::download.file(f, local_f, mode = "wb", quiet = TRUE)
        f <- local_f
    }
    read.delim(f, colClasses = "character")
})
file_url <- function(path) paste0(recount3_url, "/", path)
some <- function(x, n) x[sample(nrow(x), min(n, nrow(x))), ]
## Some files of each type of change
corrected <- subset(manifest, action == "replace")
corrected <- do.call(rbind, lapply(split(corrected, corrected$change), some, n = 4))
check(paste("The corrected files are public:", nrow(corrected), "of them"), {
    x <- heads(file_url(corrected$path))
    ok <- x$status %in% 200 & x$size == corrected$bytes & x$etag != gsub('"', "", corrected$public_etag)
    ok <- ok %in% TRUE
    if (!all(ok)) {
        message("  ", sum(!ok), " of ", length(ok), " are not the corrected ones, such as ", corrected$path[!ok][1])
    }
    all(ok)
})
check(
    "The files of the new annotations are public: all the GTF files",
    exists_url(file_url(subset(manifest, change == "new_annotations")$path))
)
new_counts <- subset(manifest, change == "new_counts")
new_counts <- rbind(
    do.call(rbind, lapply(split(new_counts, new_counts$organism), some, n = 20)),
    subset(new_counts, project %in% c("DGGCL", "ANSWER_ALS_V5"))
)
check(
    paste("The files of the new annotations are public:", nrow(new_counts), "count files"),
    exists_url(file_url(new_counts$path))
)

## Projects --------------------------------------------------------------------
load(here::here("study-explorer", "projects_meta.Rdata"))
check("projects_meta.Rdata has the public projects and numbers of samples", {
    ## A new cache, to not use old copies of the lists of samples
    projects <- do.call(rbind, lapply(
        unique(projects_meta$organism),
        available_projects,
        recount3_url = recount3_url,
        bfc = recount3_cache(tempfile("recount3_cache"))
    ))
    key <- function(x) paste(x$organism, x$project_home, x$project, x$n_samples)
    setequal(key(projects), key(projects_meta))
})

## Pages that the app links to -------------------------------------------------
check(
    "The What's New page is public, with its date",
    {
        x <- httr::GET("https://rna.recount.bio/docs/whats-new.html")
        httr::status_code(x) == 200 &&
            !grepl("UPLOAD DATE", httr::content(x, "text", encoding = "UTF-8"))
    }
)
check(
    "The new UCSC hubs are public",
    exists_url(paste0(
        "https://raw.githubusercontent.com/LieberInstitute/recount3-docs/master/UCSC_hubs/human/",
        c("LIBD_DGGCL", "ANSWER_ALS_ANSWER_ALS_V5"),
        "/hub.txt"
    ))
)

if (!all(unlist(checks))) {
    stop(
        sum(!unlist(checks)),
        " of ",
        length(checks),
        " checks failed: don't deploy the app yet.",
        call. = FALSE
    )
}
message("Everything is public: the app can be deployed.")
