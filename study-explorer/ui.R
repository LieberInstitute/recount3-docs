## The packages, data, and helper functions are in global.R

app_theme <- bs_theme(
    version = 5,
    primary = "#4A4CA0",
    success = "#3E9A36",
    danger = "#C8191E",
    "body-bg" = "#F5F6FA",
    base_font = font_collection(
        "system-ui",
        "-apple-system",
        "Segoe UI",
        "Roboto",
        "Helvetica Neue",
        "Arial",
        "sans-serif"
    ),
    code_font = font_collection(
        "ui-monospace",
        "SFMono-Regular",
        "Menlo",
        "Consolas",
        "monospace"
    ),
    "border-radius" = "0.5rem"
)

## One step of the "how it works" strip
how_step <- function(number, title, text) {
    tags$div(
        class = "how-step",
        tags$span(class = "how-step-number", number),
        tags$div(tags$strong(title), tags$div(class = "small text-muted", text))
    )
}

## One entry of the glossary
glossary_item <- function(term, ...) {
    accordion_panel(title = term, ...)
}

find_panel <- layout_sidebar(
    fillable = FALSE,
    border = FALSE,
    sidebar = sidebar(
        id = "filters",
        title = "Filter projects",
        width = 310,
        gap = "0.25rem",
        open = list(desktop = "open", mobile = "closed"),
        textInput(
            "search",
            "Search",
            placeholder = "brain, autism, SRP009615…"
        ),
        tags$div(
            class = "form-text mt-n2 mb-2",
            "Searches the project IDs, titles, and abstracts."
        ),
        selectInput("organism", "Organism", choices = organism_choices),
        selectInput("source", "Data source", choices = source_choices()),
        tags$div(
            class = "form-text mt-n2 mb-2",
            "Where the samples come from. ",
            docs_link("What are data sources?", "raw-files", "data-source-vs-collection")
        ),
        tags$label(class = "form-label", "Number of samples"),
        tags$div(
            class = "d-flex gap-2 samples-range",
            numericInput("min_samples", "Min", value = NA, min = 1, step = 1),
            numericInput("max_samples", "Max", value = NA, min = 1, step = 1)
        ),
        tags$div(class = "form-text", "Leave empty for no limit."),
        actionButton(
            "reset",
            "Reset filters",
            icon = icon("rotate-left"),
            class = "btn-outline-secondary btn-sm"
        ),
        tags$hr(class = "my-2"),
        downloadButton(
            "downloadData",
            "Download this list (CSV)",
            class = "btn-outline-primary btn-sm"
        ),
        tags$div(
            class = "form-text",
            "A table with the projects that match your filters, with their full abstracts."
        )
    ),
    tags$div(
        class = "hero",
        tags$h1(class = "hero-title", "Find RNA-seq data in recount3"),
        tags$p(
            class = "hero-lead",
            "recount3 has uniformly processed RNA-seq data for ",
            tags$strong(fmt_num(n_projects), " projects"),
            " (studies) with ",
            tags$strong(fmt_num(n_samples), " samples"),
            " from human, mouse, rat, pig, and rabbit. ",
            "This app helps you find a project and gives you the R code or the links to download its data. ",
            docs_link("Learn more about recount3.")
        ),
        tags$div(
            class = "alert alert-info d-flex gap-3 align-items-start py-2 whats-new-note",
            role = "note",
            icon("circle-info", class = "mt-1"),
            tags$div(
                tags$strong("New: "),
                "counts for GENCODE v50, a 2026 version of RefSeq, and GENCODE M25, and corrected files for many human and mouse projects. If you used recount3 before, ",
                docs_link("check what changed", "whats-new"),
                "."
            )
        ),
        tags$div(
            class = "how-steps",
            how_step(
                "1",
                "Find a project",
                "Search and filter the table, then click a row."
            ),
            how_step(
                "2",
                "Pick how to get the data",
                "R code (recommended), file links, or the genome browser."
            ),
            how_step(
                "3",
                "Analyze it",
                "Use the counts and sample information in R or your own tools."
            )
        )
    ),
    card(
        class = "projects-card",
        card_header(
            class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
            tags$span(class = "card-step", "1. Find a project"),
            tags$span(class = "small text-muted", textOutput("n_shown", inline = TRUE))
        ),
        card_body(
            tags$p(
                class = "small text-muted mb-2",
                icon("hand-pointer"),
                " Click a row to select a project."
            ),
            DTOutput("metadata", height = "auto", fill = FALSE)
        )
    ),
    tags$div(id = "project-details", uiOutput("project_details"))
)

## Map of the visitors to the recount3 websites, shown at the end of the Help
## tab. loading = "lazy" only loads it when the Help tab is opened.
visitors_card <- card(
    card_header("Where recount3 visitors come from"),
    card_body(
        tags$p(
            class = "text-muted",
            "The number of engaged visits to the recount3 websites (this app, ",
            ext_link("rna.recount.bio", "https://rna.recount.bio/"),
            ", the ",
            docs_link("documentation", "index"),
            ", and the ",
            ext_link("recount3 R package website", "https://research.libd.org/recount3/"),
            ") by country over the last 12 months, from Google Analytics. Engaged visits last longer than 10 seconds or view more than one page, which leaves out most visits from bots. We started collecting this information in December 2026. ",
            ext_link("Open the full report", visitors_report_url),
            "."
        ),
        ## Drawn by www/ga-map.js: the whole report on wide screens, and its
        ## map and table stacked on narrow ones. The positions in data-parts
        ## are in pixels on the report's 1000 x 450 canvas in Data Studio.
        tags$div(
            class = "ga-map visitors-map",
            `data-src` = visitors_embed_url,
            `data-title` = "Visitors to the recount3 websites by country",
            `data-canvas` = "1000x449",
            `data-parts` = "map:15,30,552,405;table:567,30,400,405"
        )
    )
)

## R session information, to help diagnose problems with the app
session_info_card <- card(
    card_header("App information"),
    card_body(
        tags$p(
            class = "text-muted",
            "The versions of R and of the R packages that this app uses, from this R code. If you report a problem with the app, please include this information."
        ),
        code_block(session_info_code, "session-info-code"),
        tags$details(
            class = "session-info",
            tags$summary("Show the R session information"),
            code_block(session_info_text, "session-info", language = "Output")
        )
    )
)

help_panel <- tags$div(
    class = "container-lg py-3 help-page",
    tags$h1(class = "hero-title", "How to use the study explorer"),
    layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(7, 5)),
        card(
            card_header("Step by step"),
            card_body(
                tags$ol(
                    class = "steps-list",
                    tags$li(
                        tags$strong("Find a project. "),
                        "On the ",
                        tags$em("Find data"),
                        " tab, type a word in the search box (like a tissue, a disease, or a project ID) or choose an organism and a data source. Then click a row in the table to select that project."
                    ),
                    tags$li(
                        tags$strong("Choose an annotation. "),
                        "The annotation defines which genes and exons are counted. If you are not sure, keep the default one."
                    ),
                    tags$li(
                        tags$strong("Get the data. "),
                        "Copy the R code (recommended), download the files directly, or look at the coverage of each sample in the UCSC Genome Browser."
                    ),
                    tags$li(
                        tags$strong("Share or save. "),
                        "The address of the page changes to point to the selected project, so you can bookmark it or share it. You can also download the list of projects that match your filters."
                    )
                ),
                tags$p(
                    "New to R? The ",
                    docs_link("Quick Access", "quick-access"),
                    " page of the documentation shows how to install recount3 and download a project in a few lines of code. You can also get the data from Python or the command line with the ",
                    docs_link("raw files", "raw-files"),
                    "."
                )
            )
        ),
        card(
            card_header("Need help?"),
            card_body(
                tags$ul(
                    tags$li(docs_link("recount3 documentation", "index")),
                    tags$li(docs_link("How to ask for help", "how-to-ask-for-help")),
                    tags$li(ext_link(
                        "recount3 R package documentation",
                        "https://bioconductor.org/packages/recount3"
                    )),
                    tags$li(ext_link(
                        "Report a problem on GitHub",
                        "https://github.com/LieberInstitute/recount3/issues"
                    )),
                    tags$li(docs_link("How to cite recount3", "index", "how-to-cite-recount3"))
                )
            )
        )
    ),
    card(
        card_header("Glossary"),
        card_body(
            tags$p(
                class = "text-muted",
                "The words used in recount3 and in this app, in plain language."
            ),
            accordion(
                open = FALSE,
                multiple = TRUE,
                glossary_item(
                    "Project",
                    tags$p(
                        "A set of samples that were sequenced together, usually one study. SRA projects have IDs like SRP009615 (SRP, ERP, or DRP followed by digits). GTEx and Target ALS are split into one project per tissue (like the GTEx project BRAIN), and TCGA into one project per cancer type (like BRCA for breast cancer)."
                    )
                ),
                glossary_item(
                    "Sample",
                    tags$p(
                        "One sequencing run that recount3 processed. The number of samples of a project in recount3 can be lower than in the original source, because recount3 only has RNA-seq runs that it could process. ",
                        docs_link("Runs that are not in recount3", "raw-files", "missing-runs"),
                        "."
                    )
                ),
                glossary_item(
                    "Data source (project_home)",
                    tags$p(
                        "Where the samples come from: SRA (public studies), GTEx, TCGA, and, for human, Answer ALS, Target ALS, EGA, and LIBD. In the R code, it's called ",
                        tags$code("project_home"),
                        " and looks like ",
                        tags$code("data_sources/sra"),
                        ". ",
                        docs_link("Data source vs collection", "raw-files", "data-source-vs-collection"),
                        "."
                    )
                ),
                glossary_item(
                    "Annotation",
                    tags$p(
                        "The list of genes and exons used for counting, such as GENCODE v26 or v50 for human. The ERCC and SIRV annotations are for spike-in controls added to some samples. The annotation only changes the gene and exon counts, not the exon-exon junctions or the coverage. ",
                        docs_link("Annotation files", "raw-files", "annotation-files"),
                        "."
                    )
                ),
                glossary_item(
                    "Gene, exon, and junction counts",
                    tags$p(
                        "Tables with one row per gene, exon, or exon-exon junction and one column per sample. The gene and exon counts are the sum of the base-pair coverage, not the number of reads: use ",
                        tags$code("recount3::transform_counts()"),
                        " to scale them to read counts. The junction counts are the number of reads that span each exon-exon junction. ",
                        docs_link("Count files", "raw-files", "project-level-count-files"),
                        "."
                    )
                ),
                glossary_item(
                    "RangedSummarizedExperiment (RSE)",
                    tags$p(
                        "The R object that ",
                        tags$code("recount3::create_rse_manual()"),
                        " gives you. It keeps together the counts, the information about each sample (",
                        tags$code("colData()"),
                        "), and the information about each gene or exon (",
                        tags$code("rowRanges()"),
                        "). ",
                        ext_link(
                            "SummarizedExperiment documentation",
                            "https://bioconductor.org/packages/SummarizedExperiment"
                        ),
                        "."
                    )
                ),
                glossary_item(
                    "Sample metadata",
                    tags$p(
                        "Information about each sample, in up to 5 tables: the information from the original source (like the SRA Run Selector), file locations (recount_project), quality checks (recount_qc and recount_seq_qc), and predicted and curated sample information (recount_pred). ",
                        docs_link("Metadata files", "raw-files", "project-level-metadata-files"),
                        " and ",
                        docs_link("quality check fields", "quality-check-fields"),
                        "."
                    )
                ),
                glossary_item(
                    "BigWig coverage files",
                    tags$p(
                        "One file per sample with the number of reads that cover each base of the genome. You can use them to look at a region in a genome browser, or to compute counts for regions that are not in the annotations, for example with the megadepth R package. ",
                        docs_link("BigWig files", "raw-files", "sample-level-bigwig-files"),
                        "."
                    )
                ),
                glossary_item(
                    "UCSC track hub",
                    tags$p(
                        "A link that loads the BigWig coverage files of a project as tracks in the ",
                        ext_link("UCSC Genome Browser", "https://genome.ucsc.edu/"),
                        ", so you can look at the coverage of every sample without downloading anything."
                    )
                ),
                glossary_item(
                    "Corrected files",
                    tags$p(
                        "The gene and exon counts of some projects were wrong in the original release, and have been corrected. If you used recount3 before, see ",
                        docs_link("What's New", "whats-new", "corrected-files"),
                        "."
                    )
                )
            )
        )
    ),
    visitors_card,
    session_info_card
)

page_navbar(
    id = "nav",
    title = tags$span(
        class = "d-flex align-items-center gap-2",
        tags$img(src = "recount3-logo.png", alt = "recount3", class = "brand-logo"),
        tags$span(class = "brand-name", "study explorer")
    ),
    window_title = "recount3 study explorer",
    theme = app_theme,
    fillable = FALSE,
    navbar_options = navbar_options(bg = "#FFFFFF", theme = "light"),
    header = tags$head(
        ## No favicon.ico: shinyapps.io replaces any app file with that name
        ## with its own icon, which browsers would then show
        tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
        tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = "favicon-32x32.png"),
        tags$link(rel = "apple-touch-icon", href = "apple-touch-icon.png"),
        tags$meta(
            name = "description",
            content = "Find recount3 RNA-seq projects and get the R code or links to download their data."
        ),
        tags$script(src = "google-analytics.js"),
        tags$link(rel = "stylesheet", href = "styles.css"),
        tags$script(src = "app.js"),
        tags$script(src = "ga-map.js")
    ),
    nav_panel("Find data", value = "find", icon = icon("magnifying-glass"), find_panel),
    nav_panel("Help", value = "help", icon = icon("circle-question"), help_panel),
    nav_spacer(),
    nav_item(ext_link(
        tagList(icon("book"), " Documentation"),
        docs_url(),
        class = "nav-link"
    )),
    nav_item(ext_link(
        tagList(icon("github"), " GitHub"),
        "https://github.com/LieberInstitute/recount3",
        class = "nav-link"
    ))
)
