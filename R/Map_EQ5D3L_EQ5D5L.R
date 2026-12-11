#' EQ-5D Algorithm (3L to 5L)
#'
#' Apply the algorithm developed by Hernandez, Pudney, and Wailoo (2023) for mapping between EQ-5D-3L and EQ-5D-5L.
#' \href{https://sheffield.ac.uk/nice-dsu/methods-development/mapping-eq-5d-5l-3l?googsrc=ai-uk}{Sheffield NICE DSU}
#'
#' citation: \href{https://link.springer.com/article/10.1007/s40273-022-01218-7}{Hernández Alava, M., Pudney, S. & Wailoo, A. Estimating the Relationship Between EQ-5D-5L and EQ-5D-3L: Results from a UK Population Study. PharmacoEconomics 41, 199–207 (2023). https://doi.org/10.1007/s40273-022-01218-7.}
#'
#' @param data Data table. Input data
#'
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#' }
#'
Map_EQ5D3L_EQ5D5L <- function(data) {

  ## for the mapping, recreate sex as a numeric male dummy

  data[d_sex == "female", d_male := 0]
  data[d_sex == "male", d_male := 1]

  ## drop anyone outside viable age range for the mapping
  data <- data[d_age %in% 16:100,]

  input <- as.data.frame(data)

  input_df <- input[complete.cases(input[, c("d_age","d_male","h_eq5d_score")]), ]

  ## hard-code inputs from the publicly available mapping

  age_col <- "d_age"
  male_col <- "d_male"
  qol_col = "h_eq5d_score"
  output = "5L"
  country = c("UK","UK")
  bwidth = 0.1

# ==========================================
# Epanechnikov weighting function

  fun_Epan = function(target, values, bwidth){
    # Epanechnikov weighting function
    distance = values - target                        # Calculate distance from input
    Epan = case_when(abs(distance) >= bwidth ~ 0,     # If outside bandwidth weight = 0
                     TRUE ~ 1 - (distance/bwidth)^2)
    return(Epan)
  }

# ==========================================
# Run the mapping

  # load lookup data
  tables <- ukhlsclean::load_lookup_tables()
  lookup_3to5 <- tables[[1]]
  lookup_5to3 <- tables[[2]]
  country_lookup <- tables[[3]]

  # check provided variables
  if (output!="3L" & output!="5L"){
    stop("Invalid output type! Please specify either '3L' or '5L' as an output type.")
  }
  if (!is.data.frame(input_df)){
    stop("Please input your values for conversion as a dataframe.")
  }
  # check formatting of col names
  age_col <- as.character(age_col)
  if (any(is.na(input_df[age_col]))) {
    stop("Missing 'age' data in input dataframe. Please update your input file.")
  }
  male_col <- as.character(male_col)
  if (any(is.na(input_df[male_col]))) {
    stop("Missing 'sex' data in input dataframe. Please update your input file.")
  }
  qol_col <- as.character(qol_col)
  if (any(is.na(input_df[qol_col]))) {
    stop("Missing 'domain/utility' data in input dataframe. Please update your input file or change the name of the columns you are converting.")
  }
  if (!is.numeric(bwidth) && length(qol_col)==1){
    message("Bandwidth provided is not numeric. Assuming averaged utilities of population given and bandwidths allocated according to DSU recommendations.")
    bwidth <- if_else(input_df[,qol_col] > 0.6, 0.1, 0.4)
    print(bwidth)
  }

  if (bwidth==0){
    message("Bandwidth provided is zero. Changing to 1e-6.")
    bwidth <- 1e-6
    print(bwidth)
  }

  domains <- if (length(qol_col) == 1) 0 else 1 # i.e if only a utility is being converted equal 0, if domain scores given, make equal to 1

  # select the correct table for mappings
  if (output=="3L") {
    map_table <- lookup_5to3
    given_util_col <- "X_U5"
    target_util_col <- "X_U3"
    output_col_name <- "util3L"
  } else if (output=="5L") {
    map_table <- lookup_3to5
    given_util_col <- "X_U3"
    target_util_col <- "X_U5"
    output_col_name <- "util5L"
  }

  # Get correct country column
  if (country[1] %in% country_lookup$code){
    util_col_in <- paste0(given_util_col, country[1])
  } else if (country[1] %in% country_lookup$country){
    util_col_in <- paste0(given_util_col, country_lookup[country_lookup$country==country[1], "code"])
  } else{
    stop("Invalid country! Please specify a valid country or country code.")
  }
  if (country[2] %in% country_lookup$code){
    util_col_out <- paste0("X_EU", country[2], "copula")
  } else if (country[2] %in% country_lookup$country){
    util_col_out <- paste0("X_EU", country_lookup[country_lookup$country==country[2], "code"], "copula")
  } else if (country[1] %in% country_lookup$code){
    util_col_out <- paste0("X_EU", country[1], "copula")
  } else if (country[1] %in% country_lookup$country){
    util_col_out <- paste0("X_EU", country_lookup[country_lookup$country==country[1], "code"], "copula")
  }


  # map age band
  input_df <- input_df %>%
    rename("X_male" = all_of(male_col), "tmp_age" = all_of(age_col)) %>%
    mutate(
      X_age = case_when(
        tmp_age >= 1  & tmp_age <= 5 ~ as.double(tmp_age), # 1-->5 age band category already given
        tmp_age >= 16 & tmp_age <= 34 ~ 1,                 # 16 to 34 category 1 (inclusive)
        tmp_age >= 35 & tmp_age <= 44 ~ 2,                 # 35 to 44 category 2 (inclusive)
        tmp_age >= 45 & tmp_age <= 54 ~ 3,                 # 45 to 54 category 3 (inclusive)
        tmp_age >= 55 & tmp_age <= 64 ~ 4,                 # 55 to 64 category 4 (inclusive)
        tmp_age >= 65 & tmp_age <= 100 ~ 5,                # 65 to 100 category 5 (inclusive)
        TRUE ~ 9999   # catch anything outside range
      )) %>%
    select(-tmp_age)

  if(max(input_df$X_age) == 9999) stop("Supplied age must be either between 16 and 100 or an age band (1 to 5).")

  # Mapping here
  # if individual domain data provided
  if (domains==1){
    # using the individual domain scores provided for each person (no bandwidth necessary as we just look up based on )
    input_df[qol_col] <- sapply(input_df[qol_col], as.character)   # Convert domains to character
    input_df <- input_df %>% mutate(Domain = pmap_chr(input_df[qol_col], str_c, collapse = "")) %>% # Collapse domain to single var & join
      left_join(select(map_table, all_of(c("Domain", util_col_out, "X_age", "X_male"))),
                by = c("Domain", "X_age", "X_male"))%>%
      rename(!!output_col_name := !!util_col_out)
  }

  # if utility score provided  i.e. not the domain scores (for individual - use smaller bandwidth, for population use bigger bandwidth)
  if (domains==0){
    input_df <- input_df %>% rename(!!util_col_in := all_of(qol_col)) %>%
      mutate(bwidth_val=bwidth)

    input_df_bw0 <- input_df %>% filter(bwidth_val==0)
    #
    # if (nrow(input_df_bw0) > 0){
    #   left_join(input_df,
    #             select(map_table, all_of(c("X_age", "X_male", util_col_in, util_col_out))),
    #             by=c("X_age", "X_male", util_col_in)) #%>%
    #   #summarise(X_age = mean("X_age"), X_male = mean("X_male"), util_col_out = mean("util_col_out")) #%>%
    #   #rename(!!output_col_name := Output)
    # }

    input_df_bw <- input_df %>% filter(bwidth_val!=0) %>%
      mutate(tmp = list(map_table),
             data = pmap(list(X_age, X_male, tmp), function(x, y, z) filter(z, X_age == x & X_male == y)),
             Epan = pmap(list(.[[util_col_in]], data, bwidth_val), function(x, y, z) fun_Epan(target = x, values = y[[util_col_in]], bwidth = z)),
             Output = map2_dbl(data, Epan, function(x, y) weighted.mean(x = x[[util_col_out]], w = y))) %>%
      select(-c(tmp, data, Epan)) %>% unnest_legacy() %>%
      rename(!!output_col_name := Output)

    # bind together
    input_df <- bind_rows(input_df_bw, input_df_bw0)

    # report if any values can't be mapped
    if (any(is.nan(input_df[[output_col_name]]))){
      message("Some utility values could not be mapped, consider increasing the bandwidth.")
    }
  }

  ##########################################################################
  #### Damon code - return to data frame format, keep mapped EQ-5D-5L only

  setDT(input_df)

  input_df <- input_df[, c("pidp","util5L")]
  setnames(input_df, "util5L", "h_eq5d5l_score")


  return(input_df)


}
