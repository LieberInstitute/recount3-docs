## Workaround for rtracklayer
deploy_lib <- "~/R/recount3-study-explorer-deploy"
dir.create(deploy_lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(deploy_lib, .libPaths()))
options(repos = BiocManager::repositories())
install.packages("rtracklayer", lib = deploy_lib, type = "source")
packageVersion("rtracklayer") # should be 1.73.0

## Continue deploying
library('rsconnect')
options(repos = BiocManager::repositories())
setwd(here::here("study-explorer"))
load('.deploy_info.Rdata')
rsconnect::setAccountInfo(
    name = "jhubiostatistics",
    token = deploy_info$token,
    secret = deploy_info$secret
)
rsconnect::deployApp(
    appFiles = c("ui.R", "server.R", "projects_meta.Rdata"),
    appName = "recount3-study-explorer",
    account = "jhubiostatistics"
)
