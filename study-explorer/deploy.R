## Deploy the recount3 study explorer to shinyapps.io
##
## shinyapps.io installs each package that the app uses from source, at the
## same version as in the local R library used for deploying it. Run this
## script from a fresh R session.
##
## * The December 2026 update needs recount3 1.24.23 or later. After pushing it
## to GitHub, install it with the command below, also if Bioconductor doesn't
## have it yet. check_public.R checks this version, and that all the files and
## pages that the app uses are public.
##
## * recount3: in December 2026, the Bioconductor 3.24 source repository still
## had recount3 1.23.0, so recount3 was installed from GitHub with:
## BiocManager::install("LieberInstitute/recount3@RELEASE_3_24")
## For a recount3 installed from GitHub, shinyapps.io installs it from GitHub
## too, at the same commit.
##
## Notes from deploying the app in December 2026 (Bioconductor 3.24):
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

## Stop here if something is not public yet
source(here::here("study-explorer", "check_public.R"))

## Deploy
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
