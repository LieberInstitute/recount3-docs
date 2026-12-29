## Code and data shared by ui.R and server.R
library("shiny")
library("bslib")
library("DT")
library("recount3")

## projects_meta and samples_without_bigwigs are made by obtain_abstracts.R
load("projects_meta.Rdata")

## Use https instead of http for duffel to resolve basically the same issue
## as in https://github.com/leekgroup/recount-website/issues/25
options("recount3_url" = "https://duffel.rail.bio/recount3")

## Links to the recount3 documentation website
docs_url <- function(page = "index", anchor = NULL) {
    paste0(
        "https://rna.recount.bio/docs/",
        page,
        ".html",
        if (!is.null(anchor)) paste0("#", anchor)
    )
}

## A link that opens in a new tab
ext_link <- function(text, href, ...) {
    tags$a(
        text,
        href = href,
        target = "_blank",
        rel = "noopener",
        ...,
        .noWS = "outside"
    )
}

## A block of code with a button to copy it
code_block <- function(code, id, language = "R") {
    tags$div(
        class = "code-block",
        tags$div(
            class = "code-block-header",
            tags$span(language),
            tags$button(
                type = "button",
                class = "btn btn-sm copy-btn",
                `data-target` = id,
                title = "Copy the code",
                icon("copy"),
                tags$span(class = "copy-label", "Copy")
            )
        ),
        tags$pre(tags$code(id = id, code, .noWS = "outside"), .noWS = "inside")
    )
}

## A link to the recount3 documentation
docs_link <- function(text, page = "index", anchor = NULL) {
    ext_link(text, docs_url(page, anchor))
}

## Data sources (project_home in the recount3 R package) with labels for
## people who are not familiar with them
data_sources <- data.frame(
    source = c("sra", "gtex", "tcga", "ANSWER_ALS", "TARGET_ALS", "ega", "LIBD"),
    short = c(
        "SRA",
        "GTEx",
        "TCGA",
        "Answer ALS",
        "Target ALS",
        "EGA",
        "LIBD"
    ),
    long = c(
        "SRA: public studies from the Sequence Read Archive",
        "GTEx v8: one project per tissue",
        "TCGA: one project per cancer type",
        "Answer ALS",
        "Target ALS: one project per tissue",
        "EGA: European Genome-phenome Archive",
        "LIBD: Lieber Institute for Brain Development"
    )
)

## UCSC Genome Browser genome for each organism
ucsc_genome <- c(
    human = "hg38",
    mouse = "mm10",
    rat = "rn7",
    pig = "susScr11",
    rabbit = "oryCun2"
)
organisms <- names(ucsc_genome)

## Columns used by the app
projects_meta$source <- basename(projects_meta$project_home)
projects_meta$source_short <-
    data_sources$short[match(projects_meta$source, data_sources$source)]
projects_meta$key <- paste(
    projects_meta$organism,
    projects_meta$project_home,
    projects_meta$project,
    sep = "|"
)
projects_meta$search_text <- tolower(paste(
    projects_meta$project,
    projects_meta$study_title,
    projects_meta$study_abstract
))
projects_meta$abstract_short <- ifelse(
    nchar(projects_meta$study_abstract) > 180,
    paste0(
        trimws(substr(projects_meta$study_abstract, 1, 180)),
        "…"
    ),
    projects_meta$study_abstract
)
projects_meta$project_html <- paste0(
    "<span class='project-id'>",
    projects_meta$project,
    "</span>",
    ## Only shown on phones, where the Title column is hidden
    "<div class='mobile-title d-sm-none'>",
    htmltools::htmlEscape(projects_meta$study_title),
    "</div>"
)

## Summary numbers
n_projects <- nrow(projects_meta)
n_samples <- sum(projects_meta$n_samples)
fmt_num <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

## Choices for the filters, with the number of projects of each
organism_choices <- c(
    "All organisms" = "",
    setNames(organisms, paste0(
        organisms,
        " (",
        fmt_num(as.integer(table(projects_meta$organism)[organisms])),
        " projects)"
    ))
)
source_choices <- function(organism = "") {
    meta <- if (nzchar(organism)) {
        projects_meta[projects_meta$organism == organism, ]
    } else {
        projects_meta
    }
    n <- table(meta$source)
    src <- data_sources[data_sources$source %in% names(n), ]
    c(
        "All data sources" = "",
        setNames(
            src$source,
            paste0(src$long, " (", fmt_num(as.integer(n[src$source])), ")")
        )
    )
}

## Annotations added in December 2026, and the versions of recount3 that have
## them. Their counts were made from the BigWig files, so the samples without
## BigWig files don't have them.
new_annotations <- c("gencode_v50", "refseq_r202611", "gencode_v25")
new_annotations_version <- "1.24.23 or later (Bioconductor 3.24), or 1.25.26 or later (Bioconductor devel)"

## Annotation choices for an organism, from recount3::annotation_info(). The
## first one is the default. has_new is FALSE for the projects without counts
## for the new annotations.
ann_info <- recount3::annotation_info()
annotation_choices <- function(organism, has_new = TRUE) {
    info <- ann_info[ann_info$organism == organism, ]
    if (!has_new) {
        info <- info[!info$annotation %in% new_annotations, ]
    }
    label <- paste0(
        info$annotation,
        ": ",
        info$source,
        ifelse(
            is.na(info$genome),
            paste0(" (", info$version, ")"),
            paste0(" ", info$version)
        )
    )
    label[1] <- paste(label[1], "(default)")
    setNames(info$annotation, label)
}

## Data Studio (formerly Looker Studio) report with the visitors to the
## recount3 websites by country, from Google Analytics
visitors_report_url <-
    "https://datastudio.google.com/reporting/b3b9b74d-96d9-4ab2-ad39-6a0e99265664"
visitors_embed_url <-
    "https://datastudio.google.com/embed/reporting/b3b9b74d-96d9-4ab2-ad39-6a0e99265664/page/U2eFG"

## R session information, shown at the end of the Help tab because it's
## useful for diagnosing problems with the app. It's computed once, when the
## app starts, after loading all the packages.
session_info_code <- "options(width = 120)\nsessioninfo::session_info()"
session_info_text <- local({
    old <- options(width = 120)
    on.exit(options(old))
    paste(utils::capture.output(print(sessioninfo::session_info())), collapse = "\n")
})
