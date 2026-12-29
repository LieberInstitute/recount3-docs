## The packages, data, and helper functions are in global.R

## A link to a file, with a short description
file_item <- function(text, url, description = NULL) {
    tags$li(
        tags$a(href = url, icon("download"), text),
        if (!is.null(description)) {
            tags$div(class = "small text-muted", description)
        }
    )
}

## Link to the original page of the project, when we know it
source_url <- function(current) {
    if (current$source == "sra" &&
            grepl("^[SED]RP[0-9]+$", current$project)) {
        return(list(
            text = "View on the SRA Run Selector",
            url = paste0(
                "https://www.ncbi.nlm.nih.gov/Traces/study/?acc=",
                current$project
            )
        ))
    }
    NULL
}

shinyServer(function(input, output, session) {
    ## The key (organism|project_home|project) of the selected project
    selected_key <- reactiveVal(NULL)

    ## Filters ---------------------------------------------------------------
    search_text <- debounce(reactive(input$search), 400)

    observeEvent(input$organism, {
        choices <- source_choices(input$organism)
        updateSelectInput(
            session,
            "source",
            choices = choices,
            selected = if (input$source %in% choices) input$source else ""
        )
    }, ignoreInit = TRUE)

    observeEvent(input$reset, {
        updateTextInput(session, "search", value = "")
        updateSelectInput(session, "organism", selected = "")
        updateSelectInput(session, "source", choices = source_choices(), selected = "")
        updateNumericInput(session, "min_samples", value = NA)
        updateNumericInput(session, "max_samples", value = NA)
    })

    filtered <- reactive({
        meta <- projects_meta
        if (isTruthy(input$organism)) {
            meta <- meta[meta$organism == input$organism, ]
        }
        if (isTruthy(input$source)) {
            meta <- meta[meta$source == input$source, ]
        }
        if (isTruthy(input$min_samples)) {
            meta <- meta[meta$n_samples >= input$min_samples, ]
        }
        if (isTruthy(input$max_samples)) {
            meta <- meta[meta$n_samples <= input$max_samples, ]
        }
        words <- strsplit(tolower(trimws(search_text())), "\\s+")[[1]]
        for (word in words[nzchar(words)]) {
            meta <- meta[grepl(word, meta$search_text, fixed = TRUE), ]
        }
        meta
    })

    output$n_shown <- renderText({
        n <- nrow(filtered())
        if (n == n_projects) {
            paste("All", fmt_num(n), "projects")
        } else {
            paste(fmt_num(n), "of", fmt_num(n_projects), "projects match your filters")
        }
    })

    output$downloadData <- downloadHandler(
        filename = function() {
            paste0("recount3_projects_", format(Sys.Date()), ".csv")
        },
        content = function(file) {
            write.csv(
                filtered()[, c(
                    "organism",
                    "project_home",
                    "project",
                    "n_samples",
                    "study_title",
                    "study_abstract"
                )],
                file,
                row.names = FALSE
            )
        }
    )

    ## Table of projects -----------------------------------------------------
    output$metadata <- renderDT({
        meta <- filtered()
        selected <- match(isolate(selected_key()), meta$key, nomatch = 0)
        datatable(
            meta[, c(
                "project_html",
                "organism",
                "source_short",
                "n_samples",
                "study_title",
                "abstract_short"
            )],
            colnames = c("Project", "Organism", "Source", "Samples", "Title", "Abstract"),
            rownames = FALSE,
            escape = -1, # the project column has HTML
            extensions = "Responsive",
            selection = list(
                mode = "single",
                target = "row",
                selected = if (length(selected) == 1 && selected > 0) selected
            ),
            options = list(
                pageLength = 10,
                lengthMenu = c(5, 10, 25, 50, 100),
                order = list(list(3, "desc")),
                dom = "rt<'dt-bottom'ilp>",
                autoWidth = TRUE,
                columnDefs = list(
                    list(responsivePriority = 1, targets = 0),
                    list(responsivePriority = 2, targets = 4),
                    list(responsivePriority = 3, targets = 3),
                    list(responsivePriority = 4, targets = 1),
                    list(responsivePriority = 5, targets = 2),
                    list(responsivePriority = 6, targets = 5),
                    list(className = "dt-nowrap", targets = c(0, 1, 2, 3)),
                    list(width = "30%", targets = 4),
                    list(width = "32%", targets = 5),
                    list(className = "abstract-cell", targets = 5)
                ),
                language = list(
                    info = "Showing _START_ to _END_ of _TOTAL_ projects",
                    infoEmpty = "No projects",
                    infoFiltered = "",
                    lengthMenu = "Show _MENU_ per page",
                    zeroRecords = "No projects match your filters. Try a different search or reset the filters.",
                    emptyTable = "No projects match your filters. Try a different search or reset the filters."
                )
            )
        ) |>
            formatRound("n_samples", digits = 0, mark = ",")
    })

    observeEvent(input$metadata_rows_selected, {
        key <- filtered()$key[input$metadata_rows_selected]
        if (length(key) == 1 && !identical(key, selected_key())) {
            selected_key(key)
            session$sendCustomMessage("scroll_to", "project-details")
            cur <- projects_meta[match(key, projects_meta$key), ]
            session$sendCustomMessage("track", list(
                name = "select_project",
                params = list(
                    project = cur$project,
                    organism = cur$organism,
                    data_source = cur$source
                )
            ))
        }
    })

    ## Select a project from the address of the page, such as
    ## ?project=SRP009615 or
    ## ?organism=human&project_home=data_sources/sra&project=SRP009615
    observeEvent(session$clientData$url_search, {
        query <- parseQueryString(session$clientData$url_search)
        if (!isTruthy(query$project)) {
            return()
        }
        hit <- projects_meta$project == query$project
        if (isTruthy(query$organism)) {
            hit <- hit & projects_meta$organism == query$organism
        }
        if (isTruthy(query$project_home)) {
            hit <- hit & projects_meta$project_home == query$project_home
        }
        if (any(hit)) {
            selected_key(projects_meta$key[which(hit)[1]])
            updateTextInput(session, "search", value = query$project)
        } else {
            showNotification(
                paste("Project", query$project, "was not found."),
                type = "warning"
            )
        }
    }, once = TRUE)

    current <- reactive({
        req(selected_key())
        as.list(projects_meta[match(selected_key(), projects_meta$key), ])
    })

    ## Keep the address of the page in sync with the selected project
    observeEvent(current(), {
        cur <- current()
        updateQueryString(
            paste0(
                "?organism=",
                cur$organism,
                "&project_home=",
                cur$project_home,
                "&project=",
                cur$project
            ),
            mode = "replace"
        )
    })

    ## Annotation for the selected project, with the default one if the
    ## current choice is not available for its organism
    annotation <- reactive({
        options <- unname(annotation_choices(
            current()$organism,
            has_new = current()$has_bigwigs
        ))
        if (isTruthy(input$annotation) && input$annotation %in% options) {
            input$annotation
        } else {
            options[1]
        }
    })

    ## Project details -------------------------------------------------------
    output$project_details <- renderUI({
        if (is.null(selected_key())) {
            return(card(
                class = "empty-state",
                card_body(
                    class = "text-center py-5",
                    tags$div(class = "empty-icon", icon("table-list")),
                    tags$h2(class = "h5", "2. Get the data"),
                    tags$p(
                        class = "text-muted mb-0",
                        "Select a project by clicking a row in the table above. You will then see the R code and the links to download its data."
                    )
                )
            ))
        }

        cur <- current()
        source_link <- source_url(cur)
        choices <- annotation_choices(cur$organism, has_new = cur$has_bigwigs)
        ann_selected <- isolate(input$annotation)
        if (!isTruthy(ann_selected) || !ann_selected %in% choices) {
            ann_selected <- choices[[1]]
        }

        card(
            class = "project-card",
            card_header(
                class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
                tags$span(
                    class = "card-step",
                    "2. Get the data for ",
                    tags$span(class = "project-id", cur$project)
                ),
                tags$button(
                    type = "button",
                    class = "btn btn-sm btn-outline-primary copy-link-btn",
                    title = "Copy a link to this project",
                    icon("link"),
                    tags$span(class = "copy-label", "Copy link to this project")
                )
            ),
            card_body(
                tags$h2(class = "project-title", cur$study_title),
                tags$div(
                    class = "project-facts",
                    tags$span(class = "fact", icon("dna"), cur$organism),
                    tags$span(
                        class = "fact",
                        icon("database"),
                        data_sources$long[data_sources$source == cur$source]
                    ),
                    tags$span(
                        class = "fact",
                        icon("vials"),
                        fmt_num(cur$n_samples),
                        if (cur$n_samples == 1) " sample" else " samples"
                    ),
                    if (!is.null(source_link)) {
                        ext_link(
                            tagList(icon("arrow-up-right-from-square"), source_link$text),
                            source_link$url,
                            class = "fact"
                        )
                    }
                ),
                if (nzchar(cur$study_abstract)) {
                    tags$details(
                        class = "abstract",
                        tags$summary("Read the study abstract"),
                        tags$p(cur$study_abstract)
                    )
                },
                tags$div(
                    class = "annotation-picker",
                    selectInput(
                        "annotation",
                        "Gene annotation",
                        choices = choices,
                        selected = ann_selected,
                        width = "100%"
                    ),
                    tags$div(
                        class = "form-text mt-n2",
                        "Which genes and exons are counted. It only changes the gene and exon counts. If you are not sure, keep the default. ",
                        docs_link("About the annotations", "raw-files", "annotation-files")
                    ),
                    if (!cur$has_bigwigs && cur$organism %in% c("human", "mouse")) {
                        tags$div(
                            class = "form-text",
                            "This project doesn't have counts for the ",
                            docs_link("annotations added in December 2026", "whats-new", "new-annotations"),
                            "."
                        )
                    }
                ),
                navset_underline(
                    id = "access_tabs",
                    nav_panel(
                        tagList(icon("code"), " Use R (recommended)"),
                        value = "r",
                        uiOutput("r_access")
                    ),
                    nav_panel(
                        tagList(icon("download"), " Download files"),
                        value = "files",
                        uiOutput("file_access")
                    ),
                    nav_panel(
                        tagList(icon("chart-area"), " Genome browser"),
                        value = "ucsc",
                        uiOutput("ucsc_access")
                    )
                )
            )
        )
    })

    ## R code ----------------------------------------------------------------
    output$r_access <- renderUI({
        cur <- current()
        ann <- annotation()
        is_new <- ann %in% new_annotations
        rse_code <- paste0(
            "library(\"recount3\")\n\n",
            "## Download the gene counts and the sample information\n",
            "rse_gene <- create_rse_manual(\n",
            "    project = \"", cur$project, "\",\n",
            "    project_home = \"", cur$project_home, "\",\n",
            "    organism = \"", cur$organism, "\",\n",
            "    annotation = \"", ann, "\",\n",
            "    type = \"gene\"\n",
            ")\n\n",
            "## Scale the base-pair coverage counts to read counts\n",
            "assay(rse_gene, \"counts\") <- transform_counts(rse_gene)\n\n",
            "## Information about each sample\n",
            "colData(rse_gene)"
        )
        tags$div(
            class = "pt-3",
            tags$p(
                "recount3 is an R/Bioconductor package. This code downloads the data of ",
                cur$project,
                " into a single R object (a ",
                tags$em("RangedSummarizedExperiment", .noWS = "outside"),
                ") with the counts, the information about each sample, and the information about each gene."
            ),
            tags$h3(class = "h6", "Install recount3 (only once)"),
            code_block(
                paste0(
                    "if (!requireNamespace(\"BiocManager\", quietly = TRUE)) {\n",
                    "    install.packages(\"BiocManager\")\n",
                    "}\n",
                    "BiocManager::install(\"recount3\")"
                ),
                "install-code"
            ),
            if (is_new) {
                tags$p(
                    class = "small",
                    "The ",
                    tags$code(ann),
                    paste0(
                        " annotation needs recount3 version ",
                        new_annotations_version,
                        ". Check yours with "
                    ),
                    tags$code("packageVersion(\"recount3\")", .noWS = "after"),
                    "."
                )
            },
            if (is_new && cur$n_bigwigs < cur$n_samples) {
                tags$p(
                    class = "small",
                    paste0(
                        "Only ",
                        fmt_num(cur$n_bigwigs),
                        " of the ",
                        fmt_num(cur$n_samples),
                        " samples of this project have counts for this annotation. To get all the samples, choose one of the older annotations."
                    )
                )
            },
            tags$h3(class = "h6", "Download the data"),
            code_block(rse_code, "rse-code"),
            tags$ul(
                class = "small tips",
                tags$li(
                    "For the exon counts or the exon-exon junction counts, change ",
                    tags$code("type = \"gene\""),
                    " to ",
                    tags$code("type = \"exon\""),
                    " or ",
                    tags$code("type = \"jxn\""),
                    ". Exon data uses a lot of memory."
                ),
                tags$li(
                    "The gene and exon counts are the sum of the base-pair coverage, not read counts. ",
                    tags$code("transform_counts()"),
                    " scales them so they behave like read counts. See its documentation for other options, including RPKM and TPM."
                ),
                tags$li(
                    "The files are downloaded once and cached on your computer, so running the code again is fast."
                )
            ),
            tags$p(
                class = "small mb-0",
                "More: ",
                docs_link("Quick Access", "quick-access"),
                " · ",
                docs_link("recount3 with Bioconductor", "bioconductor", "recount3"),
                " · ",
                ext_link(
                    "recount3 package vignette",
                    "https://bioconductor.org/packages/release/bioc/vignettes/recount3/inst/doc/recount3-quickstart.html"
                )
            )
        )
    })

    ## Raw files -------------------------------------------------------------
    output$file_access <- renderUI({
        cur <- current()
        ann <- annotation()
        project_url <- function(type) {
            recount3::locate_url(
                project = cur$project,
                project_home = cur$project_home,
                type = type,
                organism = cur$organism,
                annotation = ann
            )
        }
        ann_url <- function(type) {
            recount3::locate_url_ann(
                type = type,
                organism = cur$organism,
                annotation = ann
            )
        }
        jxn_urls <- project_url("jxn")
        meta_urls <- project_url("metadata")
        meta_url <- function(table) meta_urls[grep(paste0("\\.", table, "\\."), names(meta_urls))]

        tags$div(
            class = "pt-3",
            tags$p(
                "These are the files that the R code uses. Most people don't need them, but they are useful if you work with Python or other tools. They are gzip-compressed text files. ",
                docs_link("How the raw files are organized", "raw-files")
            ),
            layout_columns(
                col_widths = breakpoints(sm = 12, lg = c(6, 6)),
                tags$div(
                    tags$h3(class = "h6", paste0("Counts (", ann, ")")),
                    tags$ul(
                        class = "file-list",
                        file_item(
                            "Gene counts",
                            project_url("gene"),
                            "One row per gene and one column per sample."
                        ),
                        file_item(
                            "Exon counts",
                            project_url("exon"),
                            "One row per exon and one column per sample."
                        )
                    ),
                    tags$h3(class = "h6", "Exon-exon junctions"),
                    tags$ul(
                        class = "file-list",
                        file_item(
                            "Junction counts (MM)",
                            jxn_urls[grep("\\.MM\\.", names(jxn_urls))],
                            "Sparse matrix with the number of reads for each junction and sample."
                        ),
                        file_item(
                            "Junction information (RR)",
                            jxn_urls[grep("\\.RR\\.", names(jxn_urls))],
                            "Coordinates of each junction (the rows of the MM file)."
                        ),
                        file_item(
                            "Junction sample IDs (ID)",
                            jxn_urls[grep("\\.ID\\.", names(jxn_urls))],
                            "rail_id of each sample (the columns of the MM file)."
                        )
                    ),
                    tags$p(
                        class = "small",
                        docs_link("How to combine the 3 junction files", "raw-files", "junction-files")
                    )
                ),
                tags$div(
                    tags$h3(class = "h6", "Sample metadata"),
                    tags$ul(
                        class = "file-list",
                        file_item(
                            paste0("Original metadata (", cur$source, ")"),
                            meta_urls[1],
                            "Information from the original data source."
                        ),
                        file_item(
                            "recount_project",
                            meta_url("recount_project"),
                            "Sample IDs and other information used to locate the files."
                        ),
                        file_item(
                            "recount_qc",
                            meta_url("recount_qc"),
                            "Quality check fields, such as the number of mapped reads."
                        ),
                        if (cur$has_seq_qc_pred) {
                            tagList(
                                file_item(
                                    "recount_seq_qc",
                                    meta_url("recount_seq_qc"),
                                    "Sequence quality check fields."
                                ),
                                file_item(
                                    "recount_pred",
                                    meta_url("recount_pred"),
                                    "Curated and predicted sample information."
                                )
                            )
                        }
                    ),
                    tags$p(
                        class = "small",
                        docs_link("About the metadata files", "raw-files", "project-level-metadata-files")
                    ),
                    tags$h3(class = "h6", paste0("Annotation (", ann, ")")),
                    tags$ul(
                        class = "file-list",
                        file_item("Gene annotation (GTF)", ann_url("gene")),
                        file_item("Exon annotation (GTF)", ann_url("exon"))
                    )
                )
            ),
            tags$h3(class = "h6", "Base-pair coverage (BigWig files)"),
            if (cur$has_bigwigs) {
                tagList(
                    tags$p(
                        class = "small",
                        if (cur$n_bigwigs < cur$n_samples) {
                            paste0(
                                "BigWig files are available for ",
                                fmt_num(cur$n_bigwigs),
                                " of the ",
                                fmt_num(cur$n_samples),
                                " samples. This CSV file has the link to each of them. "
                            )
                        } else {
                            "One BigWig file per sample. This CSV file has the link to the BigWig file of each sample. "
                        },
                        docs_link("About the BigWig files", "raw-files", "sample-level-bigwig-files")
                    ),
                    downloadButton(
                        "downloadBigWigList",
                        "Download the list of BigWig files (CSV)",
                        class = "btn-outline-primary btn-sm"
                    )
                )
            } else {
                tags$p(
                    class = "small text-muted",
                    "The BigWig files are not available for this project."
                )
            }
        )
    })

    output$downloadBigWigList <- downloadHandler(
        filename = function() {
            cur <- current()
            paste0(
                "recount3_BigWig_list_",
                cur$organism,
                "_",
                cur$source,
                "_",
                cur$project,
                ".csv"
            )
        },
        content = function(file) {
            cur <- current()
            ## Locate all metadata files
            meta_urls <- recount3::locate_url(
                project = cur$project,
                project_home = cur$project_home,
                type = "metadata",
                organism = cur$organism
            )

            ## Just read in the most basic one
            meta_proj <- recount3::read_metadata(
                metadata_files = recount3::file_retrieve(
                    meta_urls[grep("recount_project", names(meta_urls))]
                )
            )

            ## Drop the samples without BigWig files
            meta_proj <- meta_proj[
                !paste(cur$organism, cur$source, cur$project, meta_proj$external_id) %in%
                    with(
                        samples_without_bigwigs,
                        paste(organism, source, project, external_id)
                    ),
            ]

            ## Locate BigWig URLs
            meta_proj$BigWigURL <- recount3::locate_url(
                project = cur$project,
                project_home = cur$project_home,
                type = "bw",
                organism = cur$organism,
                sample = meta_proj$external_id
            )

            ## Finish with a basic recount3 metadata file structure:
            ## rail_id, external_id, study plus the BigWigURL
            write.csv(
                meta_proj[, c("rail_id", "external_id", "study", "BigWigURL")],
                file,
                row.names = FALSE
            )
        }
    )

    ## UCSC Genome Browser ---------------------------------------------------
    output$ucsc_access <- renderUI({
        cur <- current()
        if (!cur$has_bigwigs) {
            return(tags$p(
                class = "pt-3 text-muted",
                "The BigWig coverage files are not available for this project, so it can't be shown in the UCSC Genome Browser."
            ))
        }
        ucsc_url <- paste0(
            "https://genome.ucsc.edu/cgi-bin/hgTracks?db=",
            ucsc_genome[[cur$organism]],
            "&lastVirtModeType=default&lastVirtModeExtraState=&virtModeType=default&virtMode=0&nonVirtPosition=&position=chr1&hubUrl=https://raw.githubusercontent.com/LieberInstitute/recount3-docs/master/UCSC_hubs/",
            cur$organism,
            "/",
            cur$source,
            "_",
            cur$project,
            "/hub.txt"
        )
        tags$div(
            class = "pt-3",
            tags$p(
                if (cur$n_bigwigs < cur$n_samples) {
                    paste0(
                        "Look at the read coverage of the ",
                        fmt_num(cur$n_bigwigs),
                        " samples with BigWig files of "
                    )
                } else {
                    "Look at the read coverage of every sample of "
                },
                cur$project,
                paste0(
                    " in the UCSC Genome Browser (",
                    ucsc_genome[[cur$organism]],
                    " genome), without downloading anything. Each sample is a track."
                )
            ),
            ext_link(
                tagList(icon("arrow-up-right-from-square"), " Open in the UCSC Genome Browser"),
                ucsc_url,
                class = "btn btn-primary"
            ),
            tags$p(
                class = "small text-muted mt-2 mb-0",
                "The browser opens at chromosome 1. Type a gene name in its search box to go to that gene. Projects with many samples can take a while to load."
            )
        )
    })
})
