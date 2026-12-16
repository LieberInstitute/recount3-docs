## Deploy the recount3 study explorer to shinyapps.io
##
## shinyapps.io installs each package that the app uses from source, at the
## same version as in the local R library used for deploying it. Run this
## script from a fresh R session.
##
## * recount3: in December 2026, the Bioconductor 3.24 source repository still
## had recount3 1.23.0, so recount3 was installed from GitHub with:
## BiocManager::install("LieberInstitute/recount3@RELEASE_3_24")
## For a recount3 installed from GitHub, shinyapps.io installs it from GitHub
## too, at the same commit.
##
## Notes from deploying the app in December 2026 (Bioconductor 3.24):
##
## * rtracklayer: the Bioconductor 3.24 binaries of rtracklayer are version
## 1.74.0, but its build fails on the Bioconductor 3.24 builders, so its
## source tarball was never published and the source repository still has
## rtracklayer 1.73.0. shinyapps.io can't install rtracklayer 1.74.0 ("Error
## fetching rtracklayer (1.74.0) source"). The workaround is to install
## rtracklayer 1.73.0 from source in a separate library, used only for
## deploying the app, so the main R library keeps rtracklayer 1.74.0. Once
## Bioconductor publishes the rtracklayer 1.74.x source, this workaround is no
## longer needed. Check with:
## available.packages(repos = BiocManager::repositories()[["BioCsoft"]], type = "source")["rtracklayer", "Version"]
##
## * renv: rsconnect uses renv to find the versions of the packages, and renv
## refuses rtracklayer 1.73.0 because it's not the latest Bioconductor 3.24
## version ("the following package(s) appear to be from a different
## Bioconductor release: rtracklayer"). Skipping this check with
## options(renv.config.snapshot.validate = FALSE) makes rsconnect record
## rtracklayer 1.73.0 from the Bioconductor 3.24 source repository, which
## shinyapps.io can install.
##
## * BiocParallel: on 2026-12-16, shinyapps.io failed with "Error fetching
## BiocParallel (1.48.0) source". Two problems were behind it:
##   1. BiocParallel 1.48.0 (Bioconductor 3.24) doesn't compile with BH
##   1.93.0-1, the CRAN version since December 2026 ("no matching member
##   function for call to 'construct_n'" in boost_patch_1_87).
##   2. CRAN put a patched BiocParallel 1.48.0.1 in its src/contrib/Transit
##   folder. rsconnect keeps only the highest version of each package across
##   all repositories, so it recorded BiocParallel as coming from CRAN, where
##   shinyapps.io can't fetch it. An update can also install 1.48.0.1 in the
##   main R library from there.
## The workaround is to install BH 1.90.0-1 (from the CRAN archive) and then
## BiocParallel 1.48.0 (from Bioconductor) in the deploy library, and to make
## rsconnect ignore CRAN's Transit folder. Once Bioconductor publishes a
## BiocParallel that compiles with BH 1.93, this workaround is no longer
## needed. Check with:
## available.packages(repos = BiocManager::repositories()[["BioCsoft"]], type = "source")["BiocParallel", "Version"]
##
## * GitHub: if shinyapps.io fails with "Error accessing GitHub repository
## LieberInstitute/recount3. HTTP 401: Unauthorized", even though the
## repository is public, reconnect (or disconnect) GitHub in the shinyapps.io
## account settings (Account > Profile) of jhubiostatistics and deploy again.
##
## * Credentials: .deploy_info.Rdata (not in git) has a list called
## deploy_info with the shinyapps.io token and secret. If shinyapps.io rejects
## them (HTTP 401 from setAccountInfo()), get new ones from the shinyapps.io
## dashboard and save them again with:
## deploy_info <- list(token = "<token>", secret = "<secret>")
## save(deploy_info, file = here::here("study-explorer", ".deploy_info.Rdata"))

## Workaround for rtracklayer: install rtracklayer 1.73.0 from source in a
## separate library that is only used for deploying the app
deploy_lib <- "~/R/recount3-study-explorer-deploy"
dir.create(deploy_lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(deploy_lib, .libPaths()))
options(repos = BiocManager::repositories())
if (!"rtracklayer" %in% rownames(installed.packages(lib.loc = deploy_lib))) {
    install.packages("rtracklayer", lib = deploy_lib, type = "source")
}
packageVersion("rtracklayer") # should be 1.73.0

## Workaround for BiocParallel: BH 1.90.0-1 and BiocParallel 1.48.0 from
## Bioconductor (not CRAN's patched 1.48.0.1) in the deploy library
deploy_pkgs <- installed.packages(lib.loc = deploy_lib)[, "Version"]
if (!identical(unname(deploy_pkgs["BH"]), "1.90.0-1")) {
    install.packages(
        "https://cran.r-project.org/src/contrib/Archive/BH/BH_1.90.0-1.tar.gz",
        repos = NULL, type = "source", lib = deploy_lib
    )
}
if (!"BiocParallel" %in% names(deploy_pkgs)) {
    install.packages(
        "BiocParallel",
        repos = BiocManager::repositories()[["BioCsoft"]],
        type = "source", lib = deploy_lib
    )
}
packageVersion("BH") # should be 1.90.0.1
packageVersion("BiocParallel") # should be 1.48.0
options(rsconnect.available_packages_filters = list(function(db) {
    db[!grepl("/src/contrib/Transit$", db[, "Repository"]), , drop = FALSE]
}))

## Workaround for renv: don't stop because rtracklayer 1.73.0 is not the
## latest Bioconductor 3.24 version
options(renv.config.snapshot.validate = FALSE)

## Continue deploying
library("rsconnect")
setwd(here::here("study-explorer"))
load(".deploy_info.Rdata")
rsconnect::setAccountInfo(
    name = "jhubiostatistics",
    token = deploy_info$token,
    secret = deploy_info$secret
)
## www has the styles, the JavaScript code, the favicon, and the Google
## Analytics tag (google-analytics.js), which only runs on shinyapps.io
rsconnect::deployApp(
    appFiles = c(
        "global.R",
        "ui.R",
        "server.R",
        "projects_meta.Rdata",
        list.files("www", full.names = TRUE)
    ),
    appName = "recount3-study-explorer",
    account = "jhubiostatistics"
)
