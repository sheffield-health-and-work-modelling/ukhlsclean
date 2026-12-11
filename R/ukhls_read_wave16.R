#' Read Understanding Society Wave 16
#'
#' Reads and performs basic cleaning operations on the UKHLS 14th wave (Jan 2024 - May 2026). Missing values as detailed below are all set to NA.
#'
#' MISSING VALUES
#'
#' \itemize{
#' \item -1 Don't know. When the respondent does not know the answer to a question.
#' \item -2 Refused: When the respondent refuses to answer a question.
#' \item -7 Proxy: A question not included in the subset of questions asked of proxy respondents.
#' obtained or not attempted.
#' \item -8 Not applicable: Used to signify that a particular variable did not apply to a given respondent
#' usually because of internal routing. For example, men in women only questions.
#' \item -9 Missing by error or implausible answer.
#' }
#'
#' @source University of Essex, Institute for Social and Economic Research. (2022). Understanding Society: Waves 1-12, 2009-2021
#' and Harmonised BHPS: Waves 1-18, 1991-2009. [data collection]. 17th Edition. UK Data Service. SN: 6614,
#' \href{https://beta.ukdataservice.ac.uk/datacatalogue/studies/study?id=6614}{DOI: 10.5255/UKDA-SN-6614-18}
#'
#' @param root Character - the root directory.
#' @param file Character - the file path and name.
#' @param full Logical - TRUE if restricting the sample to full interviews only (excluding proxies)
#' @importFrom data.table :=
#' @return Returns a data table. Note that:
#' \itemize{
#' \item Missing data ("NA", "", "-1", "-2", "-6", "-7", "-9", "-90", "-90.0", "N/A") is replace with NA,
#' except -8 ("don't know") as this is data.
#' \item All variable names are converted to lower case.
#' \item Each data point is assigned a weight of 1 as there is no weight variable supplied.
#' \item A single sampling cluster is assigned.
#' \item The probabilistic sampling unit have the year appended to them.
#' }
#' @export
ukhls_read_wave16 <- function(
    root = c("X:/"),
    file = "HAR_PR/PR/USoc/Data/SN6614_2026_12_07/tab/ukhls/",
    full = TRUE
) {

  cat(crayon::blue(crayon::underline("\tReading UKHLS Wave 16 datasets")))

  # ==========================================
  # 1. Main Individual Response File
  # ==========================================

  cat(crayon::green("\tIndividual..."))

  path <- here::here(paste0(root, file))

  data <- data.table::fread(
    paste0(path, "/p_indresp.tab"),
    showProgress = FALSE,
    na.strings = c("NA", "", "-1", "-2", "-6", "-7", "-8", "-9", "-10", "-90", "-90.0", "N/A")
  )
  if (full == TRUE) {
    # retain full interviews only
    data <- data[p_ivfio==1,]
  }

  data.table::setnames(data, names(data), tolower(names(data)))

  id_vars          <- Hmisc::Cs(pidp, pid, p_hidp, p_pno, p_psu, p_strata, p_istrtdaty, p_istrtdatm, p_istrtdatd, p_ivfio)
  demographic_vars <- Hmisc::Cs(p_sex, p_dvage, p_birthy, p_gor_dv, p_urban_dv, p_mlstat, p_marstat, p_hiqual_dv)
  prev_wave_vars   <- Hmisc::Cs(p_notempchk, p_empchk)
  econ_stat_vars   <- Hmisc::Cs(p_jbstat, p_jbhas, p_jboff, p_jboffy, p_jbterm1, p_jbterm2, p_jbsemp)
  income_vars      <- Hmisc::Cs(p_fimnnet_dv, p_fimngrs_dv,
                                p_fimnlabnet_dv, p_fimnlabgrs_dv, p_fimnmisc_dv, p_fimnprben_dv, p_fimninvnet_dv, p_fimnpen_dv, p_fimnsben_dv)
  work_vars        <- Hmisc::Cs(p_paygu_dv, p_payg_dv, p_jbhrs, p_seearngrs_dv, p_jbsic07_cc, p_jbot, p_jbotpd, p_jshrs,
                                p_jbnssec_dv, p_jbnssec3_dv, p_jbnssec5_dv, p_jbnssec8_dv, p_jbsize,
                                p_jbsoc00_cc, p_jbsoc10_cc, p_jbsoc20_cc)
  benefits_vars    <- Hmisc::Cs(p_benbase1, p_benbase2, p_benbase3, p_benbase4, p_benbase96,
                                p_benctc)
  hhfinance_vars   <- Hmisc::Cs(p_fiyrdia, p_fiyrdb1, p_fiyrdb2, p_fiyrdb3, p_fiyrdb4, p_fiyrdb5, p_fiyrdb6, p_finnow, p_finfut)
  health_vars      <- Hmisc::Cs(p_health, p_aidhh, p_sclfsat1, p_sclfsato, p_sf12pcs_dv, p_sf12mcs_dv,
                                p_scsf1, p_scsf2a, p_scsf2b, p_scsf3a, p_scsf3b, p_scsf4a, p_scsf4b, p_scsf5, p_scsf6a,
                                p_scsf6b, p_scsf6c, p_scsf7,
                                p_scghq1_dv,p_scghq2_dv,
                                p_scwemwba, p_scwemwbb, p_scwemwbc, p_scwemwbd, p_scwemwbe, p_scwemwbf, p_scwemwbg, p_swemwbs_dv)
  health_cond_vars <- Hmisc::Cs(p_hcond1, p_hcond2, p_hcond3, p_hcond4, p_hcond5, p_hcond6, p_hcond7, p_hcond8, p_hcond10, p_hcond11, p_hcond12, p_hcond13, p_hcond14, p_hcond15, p_hcond16, p_hcond21,

                                p_hcondnew1, p_hcondnew2, p_hcondnew3, p_hcondnew4, p_hcondnew5, p_hcondnew6, p_hcondnew7, p_hcondnew8, p_hcondnew10, p_hcondnew11, p_hcondnew12, p_hcondnew13, p_hcondnew14, p_hcondnew15, p_hcondnew16, p_hcondnew21,

                                p_hconds01, p_hconds03, p_hconds04, p_hconds05, p_hconds08, p_hconds11, p_hconds12, p_hconds15, p_hconds16, p_hconds21
  )
  health_care_vars <- Hmisc::Cs(p_hl2gp, p_hl2hop, p_hosp, p_hospd)
  smoke_vars       <- Hmisc::Cs(p_smoker, p_ncigs, p_giveup, p_gvupreas1, p_gvupreas2, p_gvupreas3, p_gvupreas4, p_gvupreas5, p_gvupreas6, p_gvupreas7, p_gvupreas8, p_gvupreas9, p_ecigs1)
  alc_vars         <- Hmisc::Cs(p_auditc1, p_auditc2, p_auditc3, p_auditc4, p_auditc5)
  weight_vars      <- Hmisc::Cs(p_indinus_lw, p_inding2_xw)

  names <- c(id_vars, demographic_vars, prev_wave_vars, econ_stat_vars,
             income_vars, work_vars, benefits_vars, hhfinance_vars,
             health_vars, health_care_vars, health_cond_vars, smoke_vars, alc_vars, weight_vars)
  names <- tolower(names)

  data <- data[ , names, with = F]

  ## remove wave-specific prefix
  colnames(data) <- sub("^p_", "", colnames(data))

  data[, wave_no := 15]
  data[, bhps_sample := ifelse(!is.na(pid),TRUE,FALSE)]

  # ==========================================
  # 2. Income File
  # ==========================================

  cat(crayon::green("\tIncome.."))

  data.income <- data.table::fread(
    paste0(path, "/p_income.tab"),
    showProgress = FALSE,
    na.strings = c("NA", "", "-1", "-2", "-6", "-7", "-8", "-9", "-90", "-90.0", "N/A")
  )
  colnames(data.income) <- sub("^p_", "", colnames(data.income))

  data.income <- ukhlsclean::process_income_data(data.income = data.income)

  ### for individuals not in the income file set their benefit receipt variables equal to:
  ### - 0 if a full interview (ivfio = 1)
  ### - NA if a proxy interview (ivfio = 2) as proxy respondents routed away from income questions

  income_merged <- merge(x = data, y = data.income, by="pidp", all.x=TRUE)

  cols <- paste0("ben_receipt_", c(8:16, 18:23, 33, 40, 41))
  income_merged[, (cols) := lapply(.SD, function(x) fifelse(is.na(x) & ivfio == 1, 0, x)) , .SDcols = cols]
  income_merged[, (cols) := lapply(.SD, function(x) fifelse(is.na(x) & ivfio == 2, NA_real_ , x)), .SDcols = cols]

  # ==========================================
  # 3. Household File
  # ==========================================

  cat(crayon::green("\tHousehold..."))

  data.hhold <- data.table::fread(
    paste0(path, "/p_hhresp.tab"),
    showProgress = FALSE,
    na.strings = c("NA", "", "-1", "-2", "-6", "-7", "-8", "-9", "-90", "-90.0", "N/A")
  )
  data.table::setnames(data.hhold, names(data.hhold), tolower(names(data.hhold)))

  hhold_vars          <- Hmisc::Cs(p_hidp, p_tenure_dv, p_nkids_dv, p_hhsize, p_hhtype_dv,
                                   p_nch02_dv, p_nch34_dv, p_nch511_dv, p_nch1215_dv,
                                   p_fihhmngrs1_dv, p_fihhmnlabgrs_dv,
                                   p_fihhmnnet1_dv, p_fihhmnlabnet_dv, p_fihhmnsben_dv, p_ieqmoecd_dv)

  data.hhold <- data.hhold[ , hhold_vars, with = F]
  data.table::setnames(data.hhold,
                       # old names
                       c("p_hidp", "p_tenure_dv", "p_nkids_dv", "p_hhsize","p_hhtype_dv",
                         "p_nch02_dv", "p_nch34_dv", "p_nch511_dv", "p_nch1215_dv",
                         "p_fihhmngrs1_dv", "p_fihhmnlabgrs_dv",
                         "p_fihhmnnet1_dv", "p_fihhmnlabnet_dv", "p_fihhmnsben_dv","p_ieqmoecd_dv"),
                       # new names
                       c("hidp", "hh_tenure", "hh_numchild", "hh_size", "hh_type",
                         "hh_numchild02", "hh_numchild34", "hh_numchild511", "hh_numchild1215",
                         "hh_fihhmngrs1_dv", "hh_fihhmnlabgrs_dv",
                         "hh_fihhmnnet1_dv", "hh_fihhmnlabnet_dv", "hh_fihhmnsben_dv","ieqmoecd_dv"))

  hhold_merged <- merge(x = income_merged,
                        y = data.hhold,
                        by="hidp",
                        all.x=TRUE,
                        all.y=FALSE)

  #########################################
  ######## ADD IN CROSS-WAVE DATA #########

  cat(crayon::green("\tCross-Wave..."))

  data.xwave <- data.table::fread(
    paste0(path, "/xwavedat.tab"),
    showProgress = FALSE,
    na.strings = c("NA", "", "-1", "-2", "-6", "-7", "-8", "-9", "-90", "-90.0", "N/A")
  )
  data.table::setnames(data.xwave, names(data.xwave), tolower(names(data.xwave)))

  xwave_vars  <- colnames(data.xwave[ , c("pidp","ethn_dv","dcsedfl_dv","dcsedw_dv")])

  data.xwave <- data.xwave[ , xwave_vars, with = F]
  data.table::setnames(data.xwave,
                       # old names
                       c("pidp","ethn_dv","dcsedfl_dv","dcsedw_dv"),
                       # new names
                       c("pidp","ethnicity_raw","deceased","deceased_when"))

  ####### Combine - keep all observations in the main data and drop excess xwave observations

  xwave_merged <- merge(x = hhold_merged,
                        y = data.xwave,
                        by="pidp",
                        all.x=TRUE,
                        all.y=FALSE)

  ####################################################
  #### ADD IN THE INDALL DATA ########################

  cat(crayon::green("\tIndall..."))

  data.indall <- data.table::fread(
    paste0(path, "/p_indall.tab"),
    showProgress = FALSE,
    na.strings = c("NA", "", "-1", "-2", "-6", "-7", "-8", "-9", "-90", "-90.0", "N/A")
  )
  data.table::setnames(data.indall, names(data.indall), tolower(names(data.indall)))

  indalm_vars  <- colnames(data.indall[ , c("pidp","p_hidp",
                                            "p_imd2019qe_dv","p_imd2017qni_dv",
                                            "p_imd2020qs_dv","p_imd2019qw_dv")])

  data.indall <- data.indall[ , indalm_vars, with = F]
  data.table::setnames(data.indall,
                       # old names
                       c("pidp","p_hidp",
                         "p_imd2019qe_dv","p_imd2017qni_dv",
                         "p_imd2020qs_dv","p_imd2019qw_dv"),
                       # new names
                       c("pidp","hidp",
                         "imdq_e","imdq_ni",
                         "imdq_s","imdq_w"))

  ## Combine - keep all observations in the main data and drop excess xwave observations

  data_merged <- merge(x = xwave_merged,
                       y = data.indall,
                       by = c("pidp","hidp"),
                       all.x = TRUE,
                       all.y = FALSE)

  ##########################################################################

  cat(crayon::blue(crayon::bold("\tdone\n")))

  return(data_merged)
}
