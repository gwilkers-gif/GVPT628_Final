
library(tidyverse)
library(httr2)

#####FEC Data##################################################################

#FEC candidate summary data, 2019-2020 and 2021-2022 election cycles
#https://www.fec.gov/data/browse-data/?tab=bulk-data

fec_cols <- 
  c("CAND_ID", "CAND_NAME", "CAND_ICI", "PTY_CD", "CAND_PTY_AFFILIATION",
    "TTL_RECEIPTS", "TRANS_FROM_AUTH","TTL_DISB", "TRANS_TO_AUTH", "COH_BOP", 
    "COH_COP", "CAND_CONTRIB", "CAND_LOANS", "OTHER_LOANS", "CAND_LOAN_REPAY",
    "OTHER_LOAN_REPAY", "DEBTS_OWED_BY", "TTL_INDIV_CONTRIB", "CAND_OFFICE_ST",
    "CAND_OFFICE_DISTRICT", "SPEC_ELECTION", "PRIM_ELECTION", "RUN_ELECTION",
    "GEN_ELECTION", "GEN_ELECTION_PRECENT", "OTHER_POL_CMTE_CONTRIB",
    "POL_PTY_CONTRIB", "CVG_END_DT", "INDIV_REFUNDS", "CMTE_REFUNDS")

fec117 <- read_delim(here::here("weball20.txt"), 
                     delim = "|", col_names = fec_cols)

fec117 <- fec117 |>
  select(CAND_ID, CAND_NAME, TTL_RECEIPTS)


#####Census Data###############################################################

library(tidycensus)
library(tigris)
library(sf)

#ACS 1-year surveys 

#No estimates for 117th congress, goes from 116th (2021) to 118th (2022) in 1-year ACS
#Using 1-year estimates bc the 5-year doesn't give any boundaries for districts
 #that were redistricted at some point during the time

#acs_vars <- load_variables(2024, "acs1")

demg_vars <- c(pop_total = "B01003_001",
               edu_total = "B29002_001", edu_colnodg = "B29002_005", 
               edu_asc = "B29002_006", edu_bach = "B29002_007", 
               edu_grdprf = "B29002_008",
               inc_hhmedian = "B19013_001", 
               ret_total = "B03002_001", ret_whtnh = "B03002_003")

census <- get_acs(geography = "congressional district", variables = demg_vars,
                  survey = "acs1", year = 2022, output = "wide", geometry = TRUE)

area_df <- congressional_districts(year = 2022) |>
  st_drop_geometry()

census <- left_join(census, area_df, by = join_by(GEOID == GEOID20))

census <- census |>
  mutate(pop_density = pop_totalE / ALAND20,
         ret_pct_whtnh = 100 * ret_whtnhE / ret_totalE,
         edu_pct_col = 100 * (edu_colnodgE + edu_ascE + edu_bachE + edu_grdprfE) / edu_totalE)

#Index 

census$edu_i <- vector(length = nrow(census))
for(i in 1:nrow(census)){
  if(census$edu_pct_col[[i]] <= quantile(census$edu_pct_col)[[2]]){
    census$edu_i[[i]] <- 3
    next
  }
  if(census$edu_pct_col[[i]] <= quantile(census$edu_pct_col)[[3]]){
    census$edu_i[[i]] <- 2
    next
  }
  if(census$edu_pct_col[[i]] <= quantile(census$edu_pct_col)[[4]]){
    census$edu_i[[i]] <- 1
    next
  }
  if(census$edu_pct_col[[i]] <= quantile(census$edu_pct_col)[[5]]){
    census$edu_i[[i]] <- 0
    next
  }
  else{
    census$edu_i[[i]] <- NA
  }
}

census$ret_i <- vector(length = nrow(census))
for(i in 1:nrow(census)){
  if(census$ret_pct_whtnh[[i]] <= quantile(census$ret_pct_whtnh)[[2]]){
    census$ret_i[[i]] <- 3
    next
  }
  if(census$ret_pct_whtnh[[i]] <= quantile(census$ret_pct_whtnh)[[3]]){
    census$ret_i[[i]] <- 2
    next
  }
  if(census$ret_pct_whtnh[[i]] <= quantile(census$ret_pct_whtnh)[[4]]){
    census$ret_i[[i]] <- 1
    next
  }
  if(census$ret_pct_whtnh[[i]] <= quantile(census$ret_pct_whtnh)[[5]]){
    census$ret_i[[i]] <- 0
    next
  }
  else{
    census$ret_i[[i]] <- NA
  }
}

census$inc_i <- vector(length = nrow(census))
for(i in 1:nrow(census)){
  if(census$inc_hhmedianE[[i]] <= quantile(census$inc_hhmedianE)[[2]]){
    census$inc_i[[i]] <- 3
    next
  }
  if(census$inc_hhmedianE[[i]] <= quantile(census$inc_hhmedianE)[[3]]){
    census$inc_i[[i]] <- 2
    next
  }
  if(census$inc_hhmedianE[[i]] <= quantile(census$inc_hhmedianE)[[4]]){
    census$inc_i[[i]] <- 1
    next
  }
  if(census$inc_hhmedianE[[i]] <= quantile(census$inc_hhmedianE)[[5]]){
    census$inc_i[[i]] <- 0
    next
  }
  else{
    census$inc_i[[i]] <- NA
  }
}

census$pop_i <- vector(length = nrow(census))
for(i in 1:nrow(census)){
  if(census$pop_density[[i]] <= quantile(census$pop_density, na.rm = T)[[2]]){
    census$pop_i[[i]] <- 3
    next
  }
  if(census$pop_density[[i]] <= quantile(census$pop_density, na.rm = T)[[3]]){
    census$pop_i[[i]] <- 2
    next
  }
  if(census$pop_density[[i]] <= quantile(census$pop_density, na.rm = T)[[4]]){
    census$pop_i[[i]] <- 1
    next
  }
  if(census$pop_density[[i]] <= quantile(census$pop_density, na.rm = T)[[5]]){
    census$pop_i[[i]] <- 0
    next
  }
  else{
    census$pop_i[[i]] <- NA
  }
}

census <- census |> 
  shift_geometry(geoid_column = "GEOID", preserve_area = FALSE, position = "below") |>
  select(GEOID, NAME, 
         pop_density, pop_i,
         inc_hhmedian = inc_hhmedianE, inc_i,
         edu_pct_col, edu_i,
         ret_pct_whtnh, ret_i) |>
  mutate(marginalization_i = pop_i + inc_i + edu_i + ret_i)

#####Congress Data#############################################################

#/member/congress/{congress} for member list 
 #url of detailed member info
#/member/{bioguideID} for detailed member info
 #bioguideId, name, partyname, terms, leadership, district

#Functions

paginate <- function(resp, req){
  nextpage <- resp|>
    resp_body_json()|>
    pluck("pagination", "next")
  if(is.null(nextpage)){
    return(NULL)
  }
  new_request <- nextpage|>
    request()|>
    req_url_query("api_key" = Sys.getenv("CONGRESS_API_KEY"))
  return(new_request)
}

member_url <- function(response){
  df <- response|>
    resp_body_json()|>
    pluck("members")|>
    enframe(name="index") |>
    unnest_wider(value) |>
    select(url)
  return(df)
}

member_bgid_list <- function(table){
  collection <- list()
  for(i in 1:nrow(table)){
    step1 <- request(table[[i, 1]]) |>
      req_url_query("api_key"= Sys.getenv("CONGRESS_API_KEY")) |>
      req_perform() |>
      resp_body_json()
    collection[[i]] <- step1
    print(i)
    Sys.sleep(1)
  }
  return(collection)
}

member_bgid_df <- function(list){
  df <- tibble()
  for(i in 1:length(list)){
    row <- enframe(mlist117[[i]]) |> 
      filter(name == "member") |> 
      unnest_wider(value)
    df <- bind_rows(df, row)
  }
  return(df)
}

#I'm sure there is a much better way to do this
member_bgid_unnest <- function(df){
  df |>
    select(bioguideId, district, invertedOrderName,
           leadership, partyHistory, state, terms) |>
    unnest_wider(leadership, names_sep = "_") |>
    unnest_wider(leadership_1, names_sep = "_") |>
    unnest_wider(leadership_2, names_sep = "_") |>
    unnest_wider(leadership_3, names_sep = "_") |>
    unnest_wider(leadership_4, names_sep = "_") |>
    unnest_wider(leadership_5, names_sep = "_") |>
    unnest_wider(leadership_6, names_sep = "_") |>
    unnest_wider(leadership_7, names_sep = "_") |>
    unnest_wider(leadership_8, names_sep = "_") |>
    unnest_wider(partyHistory, names_sep = "_") |>
    unnest_wider(partyHistory_1, names_sep = "_") |>
    unnest_wider(partyHistory_2, names_sep = "_") |>
    unnest_wider(terms, names_sep = "_") |>
    unnest_wider(terms_1, names_sep = "_") |>
    unnest_wider(terms_2, names_sep = "_") |>
    unnest_wider(terms_3, names_sep = "_") |>
    unnest_wider(terms_4, names_sep = "_") |>
    unnest_wider(terms_5, names_sep = "_") |>
    unnest_wider(terms_6, names_sep = "_") |>
    unnest_wider(terms_7, names_sep = "_") |>
    unnest_wider(terms_8, names_sep = "_") |>
    unnest_wider(terms_9, names_sep = "_") |>
    unnest_wider(terms_10, names_sep = "_") |>
    unnest_wider(terms_11, names_sep = "_") |>
    unnest_wider(terms_12, names_sep = "_") |>
    unnest_wider(terms_13, names_sep = "_") |>
    unnest_wider(terms_14, names_sep = "_") |>
    unnest_wider(terms_15, names_sep = "_") |>
    unnest_wider(terms_16, names_sep = "_") |>
    unnest_wider(terms_17, names_sep = "_") |>
    unnest_wider(terms_18, names_sep = "_") |>
    unnest_wider(terms_19, names_sep = "_") |>
    unnest_wider(terms_20, names_sep = "_") |>
    unnest_wider(terms_21, names_sep = "_") |>
    unnest_wider(terms_22, names_sep = "_") |>
    unnest_wider(terms_23, names_sep = "_") |>
    unnest_wider(terms_24, names_sep = "_") |>
    unnest_wider(terms_25, names_sep = "_") |>
    unnest_wider(terms_26, names_sep = "_") 
}

#Member list table

initial_req117 <- request("https://api.congress.gov/v3/")|>
  req_url_path_append("member","congress", 117) |>
  req_url_query("api_key" = Sys.getenv("CONGRESS_API_KEY"),
                "limit" = 250, "offset" = 0, "currentMember" = "false")|>
  req_throttle(rate = 2500/3600)

all_results117 <- req_perform_iterative(req = initial_req117, next_req = paginate)

member_urls117 <- resps_data(all_results117, member_url)

#Member detailed table

mlist117 <- member_bgid_list(member_urls117)
    #May be difficult to run!!!

cmember117 <- member_bgid_df(mlist117)

cmember117 <- member_bgid_unnest(cmember117)

#Current year counts and variables

cmember117$n_terms <- numeric(nrow(cmember117))
for(i in 1:nrow(cmember117)){
  cmember117$n_terms[i] <- length(mlist117[[i]]$member$terms)
}

cmember117$n_hleadership <- numeric(nrow(cmember117))
for(i in 1:nrow(cmember117)){
  cmember117$n_hleadership[i] <- length(mlist117[[i]]$member$leadership)
}

cmember117$congress <- 117
cmember117$startYear <- 2021
cmember117$endYear <- 2023
cmember117$chamber <- vector(length = nrow(cmember117))
cmember117$district_117 <- vector(length = nrow(cmember117))

for(i in 1:nrow(cmember117)){
  if(cmember117$terms_1_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_1_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_1_district[[i]]
    next
  }
  if(cmember117$terms_2_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_2_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_2_district[[i]]
    next
  }
  if(cmember117$terms_3_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_3_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_3_district[[i]]
    next
  }
  if(cmember117$terms_4_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_4_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_4_district[[i]]
    next
  }
  if(cmember117$terms_5_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_5_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_5_district[[i]]
    next
  }
  if(cmember117$terms_6_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_6_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_6_district[[i]]
    next
  }
  if(cmember117$terms_7_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_7_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_7_district[[i]]
    next
  }
  if(cmember117$terms_8_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_8_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_8_district[[i]]
    next
  }
  if(cmember117$terms_9_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_9_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_9_district[[i]]
    next
  }
  if(cmember117$terms_10_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_10_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_10_district[[i]]
    next
  }
  if(cmember117$terms_11_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_11_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_11_district[[i]]
    next
  }
  if(cmember117$terms_12_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_12_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_12_district[[i]]
    next
  }
  if(cmember117$terms_13_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_13_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_13_district[[i]]
    next
  }
  if(cmember117$terms_14_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_14_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_14_district[[i]]
    next
  }
  if(cmember117$terms_15_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_15_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_15_district[[i]]
    next
  }
  if(cmember117$terms_16_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_16_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_16_district[[i]]
    next
  }
  if(cmember117$terms_17_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_17_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_17_district[[i]]
    next
  }
  if(cmember117$terms_18_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_18_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_18_district[[i]]
    next
  }
  if(cmember117$terms_19_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_19_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_19_district[[i]]
    next
  }
  if(cmember117$terms_20_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_20_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_20_district[[i]]
    next
  }
  if(cmember117$terms_21_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_21_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_21_district[[i]]
    next
  }
  if(cmember117$terms_22_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_22_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_22_district[[i]]
    next
  }
  if(cmember117$terms_23_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_23_chamber[[i]]
    cmember117$district_117[[i]] <- cmember117$terms_23_district[[i]]
    next
  }
  if(cmember117$terms_24_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_24_chamber[[i]]
    cmember117$district_117[[i]] <- NA
    next
  }
  if(cmember117$terms_25_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_25_chamber[[i]]
    cmember117$district_117[[i]] <- NA
    next
  }
  if(cmember117$terms_26_congress[[i]] == 117){
    cmember117$chamber[[i]] <- cmember117$terms_26_chamber[[i]]
    cmember117$district_117[[i]] <- NA
  }
}

cmember117$leadership_117 <- vector(length = nrow(cmember117), mode = "character")
cmember117$hleader_dummy <- vector(length = nrow(cmember117), mode = "double")

for(i in 1:nrow(cmember117)){
  if(is.na(cmember117$leadership_1_congress[[i]])){
    cmember117$leadership_117[[i]] <- NA
    cmember117$hleader_dummy[[i]] <- 0
    next
  }
  if(cmember117$leadership_1_congress[[i]] == 117){
    cmember117$leadership_117[[i]] <- cmember117$leadership_1_type[[i]]
    cmember117$hleader_dummy[[i]] <- 1
    next
  }
  if(is.na(cmember117$leadership_2_congress[[i]])){
    cmember117$leadership_117[[i]] <- NA
    cmember117$hleader_dummy[[i]] <- 0
    next
  }
  if(cmember117$leadership_2_congress[[i]] == 117){
    cmember117$leadership_117[[i]] <- cmember117$leadership_2_type[[i]]
    cmember117$hleader_dummy[[i]] <- 1
    next
  }
  if(is.na(cmember117$leadership_3_congress[[i]])){
    cmember117$leadership_117[[i]] <- NA
    cmember117$hleader_dummy[[i]] <- 0
    next
  }
  if(cmember117$leadership_3_congress[[i]] == 117){
    cmember117$leadership_117[[i]] <- cmember117$leadership_3_type[[i]]
    cmember117$hleader_dummy[[i]] <- 1
    next
  }
  if(is.na(cmember117$leadership_4_congress[[i]])){
    cmember117$leadership_117[[i]] <- NA
    cmember117$hleader_dummy[[i]] <- 0
    next
  }
  if(cmember117$leadership_4_congress[[i]] == 117){
    cmember117$leadership_117[[i]] <- cmember117$leadership_4_type[[i]]
    cmember117$hleader_dummy[[i]] <- 1
    next
  }
  if(is.na(cmember117$leadership_5_congress[[i]])){
    cmember117$leadership_117[[i]] <- NA
    cmember117$hleader_dummy[[i]] <- 0
    next
  }
  if(cmember117$leadership_5_congress[[i]] == 117){
    cmember117$leadership_117[[i]] <- cmember117$leadership_5_type[[i]]
    cmember117$hleader_dummy[[i]] <- 1
    next
  }
  if(is.na(cmember117$leadership_6_congress[[i]])){
    cmember117$leadership_117[[i]] <- NA
    cmember117$hleader_dummy[[i]] <- 0
    next
  }
  if(cmember117$leadership_6_congress[[i]] == 117){
    cmember117$leadership_117[[i]] <- cmember117$leadership_6_type[[i]]
    cmember117$hleader_dummy[[i]] <- 1
    next
  }
  if(is.na(cmember117$leadership_7_congress[[i]])){
    cmember117$leadership_117[[i]] <- NA
    cmember117$hleader_dummy[[i]] <- 0
    next
  }
  if(cmember117$leadership_7_congress[[i]] == 117){
    cmember117$leadership_117[[i]] <- cmember117$leadership_7_type[[i]]
    cmember117$hleader_dummy[[i]] <- 1
    next
  }
  if(is.na(cmember117$leadership_8_congress[[i]])){
    cmember117$leadership_117[[i]] <- NA
    cmember117$hleader_dummy[[i]] <- 0
    next
  }
  if(cmember117$leadership_8_congress[[i]] == 117){
    cmember117$leadership_117[[i]] <- cmember117$leadership_8_type[[i]]
    cmember117$hleader_dummy[[i]] <- 1
    next
  }
  else{
    cmember117$leadership_117[[i]] <- NA
    cmember117$hleader_dummy[[i]] <- 0
  }
}

cmember117$party_117 <- vector(length = nrow(cmember117))

for(i in 1:nrow(cmember117)){
  if(is.na(cmember117$partyHistory_2_startYear[[i]])){
    cmember117$party_117[[i]] <- cmember117$partyHistory_1_partyName[[i]]
    next
  }
  if(cmember117$partyHistory_2_startYear[[i]] <= 2021){
    cmember117$party_117[[i]] <- cmember117$partyHistory_2_partyName[[i]]
    next
  }
  else{
    cmember117$party_117[[i]] <- cmember117$partyHistory_1_partyName[[i]]
  }
}

house117 <- cmember117 |>
  select(bioguideId, invertedOrderName, state, district_117, 
         congress, startYear, endYear, chamber, party_117, n_terms, 
         leadership_117, hleader_dummy, n_hleadership) |>
  filter(chamber == "House of Representatives") |>
  filter(!state %in% c("Virgin Islands", "District of Columbia", "American Samoa",
                       "Northern Mariana Islands", "Guam", "Puerto Rico"))

#house117 <- read_csv(here::here("house117.csv"))

#####Committee Data############################################################

#Got this from a PDF published by the House Clerk's office and used AI to read it.
#Will include prompt in memo

housecmt117 <- read_csv(here::here("117th_congress_member_committees.csv"))

housecmt117$a_committee <- vector(length = nrow(housecmt117), mode = "double")
for(i in 1:nrow(housecmt117)){
  if(housecmt117$`committee assignment`[[i]] %in% c("Ways and Means", "Energy and Commerce", "Appropriations", "Financial Services", "Rules")){
    housecmt117$a_committee[[i]] <- 1
  }
  else{
    housecmt117$a_committee[[i]] <- 0
  }
}

housecmt117$cleader_dummy <- vector(length = nrow(housecmt117), mode = "double")
for(i in 1:nrow(housecmt117)){
  if(is.na(housecmt117$position[[i]])){
    housecmt117$cleader_dummy[[i]] <- 0
  }
  else{
    if(housecmt117$a_committee[[i]] == 0){
      housecmt117$cleader_dummy[[i]] <- 1
    }
    if(housecmt117$a_committee[[i]] == 1){
      housecmt117$cleader_dummy[[i]] <- 2
    }
  }
}

housecmt117 <- housecmt117 |>
  group_by(`member name`) |>
  summarize(a_committee = max(a_committee),
            cleader_dummy = max(cleader_dummy))

#####Joining Data Sets#########################################################

#Name transformation
  #FEC and Congress use different candidate IDs, and committee data has no ID

house117 <- house117 |>
  mutate(name_join = invertedOrderName |> 
           str_to_lower() |> 
           str_remove_all("[.,']") |>
           str_remove_all("\".+\"") |>
           str_remove_all(" sr\\b| jr\\b| dr\\b| mr\\b| ms\\b| mrs\\b| miss\\b| phd\\b| jd\\b| ii\\b| iii\\b| iv\\b"))

house117$district_join <- vector(mode = "character", length = nrow(house117))
for(i in 1:nrow(house117)){
  if(is.na(house117$district_117[[i]])){
    house117$district_join[[i]] <- 
      paste("Congressional District (at Large) (118th Congress),", house117$state[[i]])
  }
  else{
    house117$district_join[[i]] <- 
      paste("Congressional District", house117$district_117[[i]], "(118th Congress),", house117$state[[i]])
  }
}

fec117 <- fec117 |>
  mutate(name_join = CAND_NAME |> 
           str_to_lower() |> 
           str_remove_all("[.,']") |>
           str_remove_all("\".+\"") |>
           str_remove_all("\\(.*\\)") |>
           str_remove_all(" sr\\b| jr\\b| dr\\b| mr\\b| ms\\b| mrs\\b| miss\\b| phd\\b| jd\\b| ii\\b| iii\\b| iv\\b| honorable\\b| md\\b")) |>
           #lots of titles included in the names in this data...
  group_by(name_join) |>
  summarise(TTL_RECEIPTS = max(TTL_RECEIPTS))

housecmt117 <- housecmt117 |>
  mutate(name_join = `member name` |> 
           str_to_lower() |> 
           str_remove_all("[.,']") |>
           str_remove_all("\".+\"") |>
           str_remove_all(" sr\\b| jr\\b| dr\\b| mr\\b| ms\\b| mrs\\b| miss\\b| phd\\b| jd\\b| ii\\b| iii\\b| iv\\b"))

#Joins

library(fuzzyjoin)

full_df <- stringdist_left_join(house117, fec117, 
                                by = c("name_join" = "name_join"),
                                max_dist = 2, method = "dl")
 
full_df <- stringdist_left_join(full_df, housecmt117, 
                                by = c("name_join.x" = "name_join"),
                                max_dist = 2, method = "dl")

full_df <- left_join(full_df, census, by = join_by(district_join == NAME))


#Manual correction: committee data 
#(remaining NA values: 21)

full_df <- full_df |>
  filter(!name_join.y %in% c("miller gary g", "ross deborah k", "smith aja"))

full_df$a_committee[[28]] <- 0
full_df$cleader_dummy[[28]] <- 1

full_df$a_committee[[165]] <- 0
full_df$cleader_dummy[[165]] <- 0

full_df$a_committee[[213]] <- 0
full_df$cleader_dummy[[213]] <- 0

full_df$a_committee[[265]] <- 0
full_df$cleader_dummy[[265]] <- 0

full_df$a_committee[[267]] <- 0
full_df$cleader_dummy[[267]] <- 0

full_df$a_committee[[273]] <- 0
full_df$cleader_dummy[[273]] <- 0

full_df$a_committee[[322]] <- 0
full_df$cleader_dummy[[322]] <- 0

full_df$a_committee[[330]] <- 0
full_df$cleader_dummy[[330]] <- 0

full_df$a_committee[[86]] <- 1
full_df$cleader_dummy[[86]] <- 0

full_df$a_committee[[187]] <- 1
full_df$cleader_dummy[[187]] <- 0

full_df$a_committee[[205]] <- 1
full_df$cleader_dummy[[205]] <- 0

#Manual correction: funding data 
#(remaining NA values: 15)

# full_df |> 
#   filter(is.na(name_join.y)) |> 
#   select(name_join.x, TTL_RECEIPTS) |>
#   write_csv("receipts_corrections.csv")

  #Manually entered values in excel, checking names by eye
receipt_fix <- read_csv(here::here("receipts_corrections.csv"))

full_df <- left_join(full_df, receipt_fix, by = join_by(name_join.x == name_join.x)) |> 
  mutate(TTL_RECEIPTS = coalesce(TTL_RECEIPTS.x, TTL_RECEIPTS.y))

#Index construction

full_df$receipts_i <- vector(length = nrow(full_df))
for(i in 1:nrow(full_df)){
  if(is.na(full_df$TTL_RECEIPTS[[i]])){
    full_df$receipts_i[[i]] <- NA
    next
  }
  if(full_df$TTL_RECEIPTS[[i]] <= quantile(full_df$TTL_RECEIPTS, na.rm=T)[[2]]){
    full_df$receipts_i[[i]] <- 0
    next
  }
  if(full_df$TTL_RECEIPTS[[i]] <= quantile(full_df$TTL_RECEIPTS, na.rm=T)[[3]]){
    full_df$receipts_i[[i]] <- 1
    next
  }
  if(full_df$TTL_RECEIPTS[[i]] <= quantile(full_df$TTL_RECEIPTS, na.rm=T)[[4]]){
    full_df$receipts_i[[i]] <- 2
    next
  }
  if(full_df$TTL_RECEIPTS[[i]] <= quantile(full_df$TTL_RECEIPTS, na.rm=T)[[5]]){
    full_df$receipts_i[[i]] <- 3
    next
  }
  else{
    full_df$receipts_i[[i]] <- NA
  }
}

full_df$leadership_i <- vector(length = nrow(full_df))
for(i in 1:nrow(full_df)){
  
  if(full_df$hleader_dummy[[i]] == 1){
    full_df$leadership_i[[i]] <- 3
    next
  }
  
  if(is.na(full_df$cleader_dummy[[i]])){
    full_df$leadership_i[[i]] <- NA
    next
  }
  
  if(full_df$hleader_dummy[[i]] == 0){
    
    if(full_df$cleader_dummy[[i]] == 0){
      full_df$leadership_i[[i]] <- 0
      next
    }
    else{
      full_df$leadership_i[[i]] <- 1
      next
    }
  }
  else{
    full_df$leadership_i[[i]] <- NA
  }
}

full_df$seniority_i <- vector(length = nrow(full_df))
for(i in 1:nrow(full_df)){
  if(full_df$n_terms[[i]] <= quantile(full_df$n_terms)[[2]]){
    full_df$seniority_i[[i]] <- 0
    next
  }
  if(full_df$n_terms[[i]] <= quantile(full_df$n_terms)[[3]]){
    full_df$seniority_i[[i]] <- 1
    next
  }
  if(full_df$n_terms[[i]] <= quantile(full_df$n_terms)[[4]]){
    full_df$seniority_i[[i]] <- 2
    next
  }
  if(full_df$n_terms[[i]] <= quantile(full_df$n_terms)[[5]]){
    full_df$seniority_i[[i]] <- 3
    next
  }
  else{
    full_df$seniority_i[[i]] <- NA
  }
}

#Final Table

full_df <- full_df |>
  mutate(influence_i = seniority_i + leadership_i + receipts_i + a_committee) |>
  select(bioguideId, GEOID, invertedOrderName, state, district_117, congress, 
         startYear, endYear, chamber, party_117, 
         #basic info
         n_terms, seniority_i,
         #seniority
         receipts = TTL_RECEIPTS, receipts_i,
         #receipts
         committee_i = a_committee, cleader_dummy, 
         hleadership_117 = leadership_117, hleader_dummy, n_hleadership, leadership_i,
         #committee & leadership
         pop_density, pop_i,
         #age
         inc_hhmedian, inc_i,
         #income
         edu_pct_col, edu_i,
         #education
         ret_pct_whtnh, ret_i,
         #race/ethnicity
         marginalization_i, influence_i,
         #final indices
         geometry)

#write_csv(full_df, "final_project_full_table.csv")

#####Regression Analysis#######################################################

library(modelsummary)

#Variable transformations

full_df <- mutate(full_df, 
                  leadership_dummy = if_else(leadership_i == 0, 0, 1),
                  pop_density_km = pop_density * 1000000,
                  inc_hhmedian_1k = inc_hhmedian / 1000)

#Models

lm_receipts <- lm(formula = receipts ~ inc_hhmedian_1k + pop_density_km + ret_pct_whtnh + edu_pct_col,
                  data = full_df)

lm_seniority <- lm(formula = n_terms ~ inc_hhmedian_1k + pop_density_km + ret_pct_whtnh + edu_pct_col,
                  data = full_df)

glm_committee <- glm(formula = committee_i ~ inc_hhmedian_1k + pop_density_km + ret_pct_whtnh + edu_pct_col,
                     data = full_df, family = binomial(link = "logit"))

glm_leadership <- glm(formula = leadership_dummy ~ inc_hhmedian_1k + pop_density_km + ret_pct_whtnh + edu_pct_col + party_117,
                      data = full_df, family = binomial(link = "logit"))

#Table Display

modelsummary(list("Receipts" = lm_receipts, "Seniority" = lm_seniority), 
             estimate = "{estimate}{stars}",
             statistic = NULL, 
             coef_rename = c("inc_hhmedian_1k" = "Median Household Income ($1K)",
                             "pop_density_km" = "Population Density (1/km^2)", 
                             "ret_pct_whtnh" = "% White, Non-Hispanic",
                             "edu_pct_col" = "% College Attendance"),
             gof_map = c("nobs", "adj.r.squared"),
             fmt = fmt_statistic("estimate" = 2, "r.squared" = 3),
             title = "OLS Model",
             notes = "+ = .1, * = .05, ** = .01, *** = .001")

modelsummary(list("Leadership" = glm_leadership, "Committee" = glm_committee), 
             estimate = "{estimate}{stars}",
             statistic = NULL, 
             coef_rename = c("inc_hhmedian_1k" = "Median Household Income ($1K)",
                             "pop_density_km" = "Population Density (1/km^2)", 
                             "ret_pct_whtnh" = "% White, Non-Hispanic",
                             "edu_pct_col" = "% College Attendance",
                             "party_117Republican" = "Party"),
             gof_map = c("nobs"),
             title = "Logistic Model",
             notes = "+ = .1, * = .05, ** = .01, *** = .001")

#Line Graph of Median Income vs Campaign Receipts

ggplot(full_df, aes(x=inc_hhmedian, y=receipts))+
  geom_smooth(method="lm") +
  labs(x = "Household Median Income", y = "Campaign Receipts") +
  scale_y_continuous(label = scales::label_dollar(scale = .000001, suffix = "M")) +
  scale_x_continuous(label = scales::label_dollar(scale = .001, suffix = "K")) +
  theme_minimal()

#Differences in Predicted Probabilities

lo10 <-  - 2.688 - 0.003752 * mean(full_df$inc_hhmedian_1k, na.rm = T) + 0.00008608 * 10 - 0.007736 * mean(full_df$ret_pct_whtnh, na.rm = T) - 0.01917 * mean(full_df$edu_pct_col, na.rm = T)
lo1000 <- - 2.688 - 0.003752 * mean(full_df$inc_hhmedian_1k, na.rm = T) + 0.00008608 * 1000 - 0.007736 * mean(full_df$ret_pct_whtnh, na.rm = T) - 0.01917 * mean(full_df$edu_pct_col, na.rm = T)
RCPA3::inverse.logit(lo1000) - RCPA3::inverse.logit(lo10)


#####Additional Data Visualization#############################################

library(patchwork)

#Variable transformations

full_df <- mutate(full_df, log_pop_density = log10(pop_density))

#Scatter plot matrix: inc_hhmedian, edu_pct_col, age_median, ret_pct_whtnh

inc_edu <- ggplot(full_df, aes(inc_hhmedian, edu_pct_col)) +
  geom_point(alpha = 0.1) +
  theme_minimal() +
  guides(x = guide_axis(title = ""), 
         y = guide_axis(title = "% College Attendance"))

inc_pop <- ggplot(full_df, aes(inc_hhmedian, log_pop_density)) +
  geom_point(alpha = 0.1) +
  theme_minimal() +
  guides(x = guide_axis(title = ""), 
         y = guide_axis(title = "Logged Population Density"))

inc_ret <- ggplot(full_df, aes(inc_hhmedian, ret_pct_whtnh)) +
  geom_point(alpha = 0.1) +
  theme_minimal() +
  guides(x = guide_axis(title = "Median Income"), 
         y = guide_axis(title = "% Non-Hispanic White"))

edu_pop <- ggplot(full_df, aes(edu_pct_col, log_pop_density)) +
  geom_point(alpha = 0.1) +
  theme_minimal() +
  guides(x = guide_axis(title = ""), 
         y = guide_axis(title = ""))

edu_ret <- ggplot(full_df, aes(edu_pct_col, ret_pct_whtnh)) +
  geom_point(alpha = 0.1) +
  theme_minimal() +
  guides(x = guide_axis(title = "% College Attendance"), 
         y = guide_axis(title = ""))

pop_ret <- ggplot(full_df, aes(log_pop_density, ret_pct_whtnh)) +
  geom_point(alpha = 0.1) +
  theme_minimal() +
  guides(x = guide_axis(title = "Logged Population Density"), 
         y = guide_axis(title = ""))

empty <- ggplot() + 
  theme_void()

(inc_edu + empty + empty) / (inc_pop + edu_pop + empty) / (inc_ret + edu_ret + pop_ret)

#Visualization of relationships: outcomes

full_df$leadership_cat <- as.factor(full_df$leadership_i)
full_df$committee_cat <- as.factor(full_df$committee_i)

  #Seniority vs Leadership

full_df |>
  select(leadership_cat, n_terms) |>
  drop_na() |>
  ggplot(aes(x = leadership_cat, y = n_terms)) +
  geom_boxplot(outliers = FALSE) +
  geom_jitter(alpha = 0.1, width = 0.3) +
  theme_minimal() +
  labs(x = "Leadership Position", y = "Number of Terms") +
  scale_x_discrete(label = c("No Leadership", "Committee Leadership", "House Leadership"))

  #Seniority vs Committee

full_df |>
  select(committee_cat, n_terms) |>
  drop_na() |>
  ggplot(aes(x = committee_cat, y = n_terms)) +
  geom_boxplot(outliers = FALSE) +
  geom_jitter(alpha = 0.1, width = 0.3) +
  theme_minimal() +
  labs(x = "Committee Prestige", y = "Number of Terms") +
  scale_x_discrete(label = c("Not on 'A' committee", "On 'A' committee"))

  #Receipts vs Leadership

full_df |>
  select(leadership_cat, receipts) |>
  drop_na() |>
  ggplot(aes(x = leadership_cat, y = receipts)) +
  geom_boxplot(outliers = FALSE) +
  geom_jitter(alpha = 0.1, width = 0.3) +
  theme_minimal() +
  labs(x = "Leadership Position", y = "Campaign Receipts") +
  scale_y_continuous(label = scales::label_dollar(scale = .000001, suffix = "M")) +
  scale_x_discrete(label = c("No Leadership", "Committee Leadership", "House Leadership"))

full_df |>
  select(leadership_cat, receipts) |>
  filter(leadership_cat != "3") |>
  drop_na() |>
  ggplot(aes(x = leadership_cat, y = receipts)) +
  geom_boxplot(outliers = FALSE) +
  theme_minimal() +
  labs(x = "Leadership Position", y = "Campaign Receipts") +
  scale_y_continuous(label = scales::label_dollar(scale = .000001, suffix = "M")) +
  scale_x_discrete(label = c("No Leadership", "Committee Leadership"))

  #Receipts vs Committee

full_df |>
  select(committee_cat, receipts) |>
  drop_na() |>
  ggplot(aes(x = committee_cat, y = receipts)) +
  geom_boxplot(outliers = FALSE) +
  geom_jitter(alpha = 0.1, width = 0.3) +
  theme_minimal() +
  labs(x = "Committee Prestige", y = "Campaign Receipts") +
  scale_y_continuous(label = scales::label_dollar(scale = .000001, suffix = "M")) +
  scale_x_discrete(label = c("Not on 'A' committee", "On 'A' committee"))

full_df |>
  select(committee_cat, receipts) |>
  drop_na() |>
  ggplot(aes(x = committee_cat, y = receipts)) +
  geom_boxplot(outliers = FALSE) +
  theme_minimal() +
  labs(x = "Committee Prestige", y = "Campaign Receipts") +
  scale_y_continuous(label = scales::label_dollar(scale = .000001, suffix = "M")) +
  scale_x_discrete(label = c("Not on 'A' committee", "On 'A' committee"))

#Political marginalization index map and histogram

ggplot(census, aes(geometry = geometry, fill = marginalization_i)) +
  geom_sf() + 
  theme_void() +
  scale_fill_distiller(name = "Marginalization \nIndex", palette= "BuPu",
                       direction = 1)

ggplot(census, aes(x = marginalization_i)) +
  geom_bar() + 
  theme_minimal() +
  labs(x = "Marginalization Index", y = "Number of Districts") +
  scale_x_continuous(breaks = c(0:12), minor_breaks = NULL)

#Congress member influence index map and histogram

ggplot(full_df, aes(geometry = geometry, fill = influence_i)) +
  geom_sf() + 
  theme_void() +
  scale_fill_distiller(name = "Influence \nIndex", palette= "BuPu",
                       direction = 1)

ggplot(full_df, aes(x = influence_i)) +
  geom_bar() + 
  theme_minimal() +
  labs(x = "Influence Index", y = "Number of Members") +
  scale_x_continuous(breaks = c(0:10), minor_breaks = NULL)

#Index Point Estimate Plot

index_summary <- full_df |>
  group_by(marginalization_i) |>
  summarize(influence_mean = mean(influence_i, na.rm = T),
            influence_se = 2 * sd(influence_i, na.rm = T) / sqrt(length(influence_i)))

ggplot(index_summary, aes(x = marginalization_i, y = influence_mean)) +
  geom_point() +
  geom_errorbar(ymin = index_summary$influence_mean - index_summary$influence_se, 
                ymax = index_summary$influence_mean + index_summary$influence_se,
                width = 0.3) +
  theme_minimal() +
  labs(x = "Marginalization Index", y = "Mean Influence Index \n(+/- 2 SE)") +
  scale_x_continuous(breaks = c(0:12), minor_breaks = NULL) +
  scale_y_continuous(limits = c(0,6))
