# Rscript ci/check-bank-paper.R STABILITY_DIR YEAR BUYER_TOPHOLD TARGET_TOPHOLD [parameters.rds]
library(financial)
args <- commandArgs(TRUE)
stopifnot(length(args) %in% 4:5)
setwd(args[1])
ref <- new.env(parent=globalenv())
for(path in c("stan_io","stan_primitives","participation_history","rate_equilibrium"))
  sys.source(sprintf("code/lib/%s.R",path),ref)
year <- as.integer(args[2]); pair <- args[3:4]
d <- ref$load_stan_data(sprintf("data/processed/%d/stability_sim_data.RData",year))
panel <- readRDS(sprintf("data/processed/%d/stability_sim_panel.rds",year))
path <- if(length(args)==5) args[5] else sprintf("output/cmdstan/stability_%d/optimized_values.rds",year)
p <- ref$extract_params(readRDS(path),path)
ids <- panel$bank_id[match(pair,panel$tophold)]
fit <- bank_fit(p,d,panel=panel)
history_file <- sprintf("output/participation/%d/innovations.csv",year)
histories <- list(NULL)
if(file.exists(history_file)) histories[[2L]] <- subset(read.csv(history_file),year < as.integer(args[2]))
for(county in c(FALSE,TRUE)) for(history in histories) {
  baseline <- ref$solve_bank_merger(ref$prepare_merger_game(d,panel,p,ids,county=county,history=history),ids)
  z <- antitrust::simulate(fit,pair=pair,county=county,history=history)@model@result
  for(stage in c("pre","comp","full"))
    stopifnot(isTRUE(all.equal(baseline[[stage]]$rates,z[[stage]]$rates,tolerance=1e-11)))
  stopifnot(isTRUE(all.equal(baseline$saving_dollars,z$saving_dollars,tolerance=1e-11)))
  print(c(county=county,historical=!is.null(history),z$saving_dollars))
}
