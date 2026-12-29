library("recount3")
library("here")
library("sessioninfo")

## Obtain all available samples. With SGE, each task is one organism.
organisms <- c("human", "mouse", "rat", "pig", "rabbit")
if (Sys.getenv("SGE_TASK_ID") != "") {
    organisms <- organisms[as.integer(Sys.getenv("SGE_TASK_ID"))]
}
## RECOUNT3_PROJECTS_URL: see study-explorer/obtain_abstracts.R
samples <- do.call(rbind, lapply(
    organisms,
    available_samples,
    recount3_url = Sys.getenv(
        "RECOUNT3_PROJECTS_URL",
        getOption("recount3_url", "http://duffel.rail.bio/recount3")
    )
))

## Only create hubs for samples with BigWig files, and for projects that don't
## have a hub yet or whose hub has other samples. projects_meta and
## samples_without_bigwigs are created by study-explorer/obtain_abstracts.R
load(here("study-explorer", "projects_meta.Rdata"))
with_bigwigs <- subset(projects_meta, has_bigwigs)
samples <- samples[
    paste(samples$organism, samples$project_home, samples$project) %in%
        paste(
            with_bigwigs$organism,
            with_bigwigs$project_home,
            with_bigwigs$project
        ),
]
hub_dirs <- here(
    "UCSC_hubs",
    samples$organism,
    paste0(samples$file_source, "_", samples$project)
)
without_bigwigs <- paste(samples$organism, samples$file_source, samples$project, samples$external_id) %in%
    with(samples_without_bigwigs, paste(organism, source, project, external_id))
samples <- samples[!without_bigwigs, ]
hub_dirs <- hub_dirs[!without_bigwigs]

## The samples of a hub
hub_samples <- function(hub_dir) {
    f <- list.files(hub_dir, "^trackDb.txt$", recursive = TRUE, full.names = TRUE)
    if (length(f) != 1) {
        return(character())
    }
    x <- readLines(f)
    sub("^track ", "", x[startsWith(x, "track ")])
}
by_hub <- split(samples$external_id, hub_dirs)
same <- unlist(parallel::mclapply(names(by_hub), function(hub_dir) {
    setequal(hub_samples(hub_dir), by_hub[[hub_dir]])
}, mc.cores = 4))
to_make <- names(by_hub)[!same]
samples <- samples[hub_dirs %in% to_make, ]
sub(here("UCSC_hubs"), "", to_make, fixed = TRUE)
nrow(samples)

## create_hub() needs a new directory
unlink(to_make, recursive = TRUE)

## Test with DRP001299
# x <- subset(samples, project == "DRP001299")
# create_hub(
#     x,
#     hub_name = "DRP001299",
#     email = "lcolladotor@gmail.com",
#     output_dir = here("UCSC_hubs", "mouse", "sra_DRP001299")
# )

## test with
## https://genome.ucsc.edu/cgi-bin/hgTracks?db=mm10&lastVirtModeType=default&lastVirtModeExtraState=&virtModeType=default&virtMode=0&nonVirtPosition=&position=chr1&hubUrl=https://raw.githubusercontent.com/LieberInstitute/recount3-docs/master/UCSC_hubs/mouse/sra_DRP001299/hub.txt

## can also work for one sample at a time like at
## http://genome.ucsc.edu/cgi-bin/hgTracks?db=mm10&position=chr1&hgct_customText=track%20type=bigWig%20name=DRR014696%20description=%22a%20bigWig%20track%22%20visibility=full%20bigDataUrl=http://duffel.rail.bio/recount3/mouse/data_sources/sra/base_sums/99/DRP001299/96/sra.base_sums.DRP001299_DRR014696.ALL.bw

## Create for all projects
samples_by_proj <-
    split(samples, paste0(samples$project, "-", samples$organism))
xx <- lapply(samples_by_proj, function(x) {
    create_hub(
        x,
        hub_name = x$project[1],
        email = "lcolladotor@gmail.com",
        output_dir = here(
            "UCSC_hubs",
            x$organism[1],
            paste0(x$file_source[1], "_", x$project[1])
        )
    )
})

## test a large one (GTEx brain) with
## https://genome.ucsc.edu/cgi-bin/hgTracks?db=hg38&lastVirtModeType=default&lastVirtModeExtraState=&virtModeType=default&virtMode=0&nonVirtPosition=&position=chr1&hubUrl=https://raw.githubusercontent.com/LieberInstitute/recount3-docs/master/UCSC_hubs/human/gtex_BRAIN/hub.txt

## Reproducibility information
print('Reproducibility information:')
Sys.time()
proc.time()
options(width = 120)
session_info()
