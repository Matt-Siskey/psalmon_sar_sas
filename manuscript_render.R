# rm(list=ls())
library(quarto)
library(glue)

# smolt_param <-"true"
# species_param  <-"1"
# run_param      <-"1"
# system_param   <-"r5_lewis"
yr_trim_param  <-"true"
yr_start_param <-2013
yr_end_param   <-2021
adult_age_param <-3
expansion_param <-"sar_total" # sar_cwt
mitchell_param <-"true"

wd_manu  <-"C:/Users/sism1477/OneDrive - Washington State Executive Branch Agencies/DFW-Team FP Westside Hatchery MandE - R/psalmon_sar_sas/"
wd_calc  <-"C:/Users/sism1477/OneDrive - Washington State Executive Branch Agencies/DFW-Team FP Westside Hatchery MandE - R/psalmon_sar_sas/notebooks/"
# filename <-paste0(system_param,"_",species_param, "_", run_param, "_sars_BY", paste(yr_start_param, yr_end_param,sep="-")) # "_", Sys.Date(),
filename <-"missing production report"

##### SARS Calculator
setwd(wd_calc)
dash_ms_param <-"dash"
quarto_render(input = "psalmon_sar_sas_mitchell.qmd", 
              metadata = list(
                format = list(
                  html = list(
                    toc = TRUE,
                    "embed-resources" = TRUE,
                    "self-contained-math" = TRUE
                  )
                ),
                comments = list(hypothesis = TRUE),
                lightbox = TRUE,
                scrolling = TRUE),
              execute_params = list(yr_trim   = TRUE,
                                    yr_start  = 2013,
                                    yr_end    = 2021,
                                    adult_age = 3,
                                    cwt_expanded = "sar_total",
                                    # system    = system_param,
                                    # sp        = species_param,
                                    # run       = run_param,
                                    # smolt     = smolt_param,
                                    mitchell  = TRUE,
                                    dash_ms   = "dash"),
              output_file = filename,
              output_format = "dashboard")


##### Manuscript 
# set params manually in manuscript.qmd & psalmon_sar_sas.qmd
setwd(wd_manu)
dash_ms_param <-"ms"
quarto_render(input = paste0(wd_manu,"manuscript_missingprod.qmd"),
              output_file = filename,
              output_format = c("pdf")) # ,"html"
