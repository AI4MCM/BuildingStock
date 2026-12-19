#!/usr/bin/env Rscript
# Replay the two category models from the actual v4.5.8 production expressions.
argv <- commandArgs(TRUE)
stopifnot(length(argv)==1L, !file.exists(argv[1]))
root <- dirname(normalizePath(sub("^--file=", "", grep("^--file=",commandArgs(FALSE),value=TRUE)[1])))
stock <- file.path(root,"ScientificData_R2_v4_5_8_Reproduction")
f <- file.path(stock,"code","BHENET_3_MIandEC.R")
src <- readLines(f,warn=FALSE,encoding="UTF-8")
block <- function(start,end) {
  i <- grep(start,src);j <- grep(end,src);stopifnot(length(i)==1)
  src[i:min(j[j>=i])]
}
RUN_SEED <- 2026L
N_WORKERS <- 4L
suppressPackageStartupMessages(library(ranger))
eval(parse(text=block("^set_stage_seed <- function","^\\}")))
MI_mixed_fname <- file.path(stock,"inputs/mixeduse_mi/MI_MixedUse_Mar2025.xlsx")
eval(parse(text=block("^MI_mixed_df <- readxl::read_xlsx","^MI_mixed_df\\$NetArea <-")))
eval(parse(text=block("^  seed_nonres_concrete <-","^  \\)$")[seq_len(7L)]))
eval(parse(text=block("^  seed_nonres_rebar <-","^  \\)$")[seq_len(7L)]))
stopifnot(nrow(MI_mixed_df)==10L)
estimate <- function(model) predict(model, data=as.data.frame(MI_mixed_df), num.threads=N_WORKERS)$predictions
result <- data.frame(Structure=MI_mixed_df$Structure,AreaMid_m2=MI_mixed_df$NetArea,
                    Source_concrete_kg_m2=MI_mixed_df$Concrete,Source_rebar_kg_m2=MI_mixed_df$Rebar,
                    Predicted_concrete_kg_m2=estimate(MI_nonres_m_concrete),
                    Predicted_rebar_kg_m2=estimate(MI_nonres_m_rebar))
ref <- read.csv(file.path(stock,'results/r2_v4_5_8_nonres_qc.csv'))
ref <- ref[ref$region=='National',]
observed <- c(range(result$Predicted_concrete_kg_m2),range(result$Predicted_rebar_kg_m2))
target <- as.numeric(ref[1,c('nonres_concrete_mi_min_kg_m2','nonres_concrete_mi_max_kg_m2','nonres_steel_mi_min_kg_m2','nonres_steel_mi_max_kg_m2')])
stopifnot(nrow(ref)==1L, max(abs(target-observed)) < 1e-8)
write.csv(result,argv[1],row.names=FALSE)
cat("Seeds:",seed_nonres_concrete,seed_nonres_rebar,"; maximum difference:",max(abs(target-observed)),"kg/m2\n")
