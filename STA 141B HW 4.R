library(httr2)
library(xml2)
library(jsonlite)
library(dplyr)
library(stringr)
library(tibble)
library(purrr)
library(readr)


# Part 1A: Start from NPR elections page

start_url <- "https://www.npr.org/sections/elections/"

resp <- request(start_url) |>
  req_user_agent("STA141B election results assignment") |>
  req_perform()

stopifnot(resp_status(resp) == 200)

start_html <- resp_body_string(resp)
start_doc <- read_html(start_html)

links <- xml_find_all(start_doc, "//a")

npr_links <- tibble(
  text = str_squish(xml_text(links)),
  href = xml_attr(links, "href")
) |>
  filter(!is.na(href), href != "")

election_2024_link <- npr_links |>
  filter(str_detect(href, "2024-election-results")) |>
  distinct(href) |>
  slice(1) |>
  pull(href)

election_2024_link



# Part 1B: Open NPR 2024 election results page


main_url <- election_2024_link

main_resp <- request(main_url) |>
  req_user_agent("STA141B election results assignment") |>
  req_perform()

stopifnot(resp_status(main_resp) == 200)

main_html <- resp_body_string(main_resp)
main_doc <- read_html(main_html)

main_doc



# Part 1C: Extract state result links from NPR page


page_links <- xml_find_all(main_doc, "//a")

link_table <- tibble(
  text = str_squish(xml_text(page_links)),
  href = xml_attr(page_links, "href")
) |>
  filter(!is.na(href), href != "")

state_links <- link_table |>
  filter(str_detect(href, "\\.html$")) |>
  filter(!str_detect(href, "house|senate|governor")) |>
  mutate(
    state_url = if_else(
      str_detect(href, "^https?://"),
      href,
      paste0("https://apps.npr.org/2024-election-results/", href)
    ),
    state_slug = str_remove(href, "\\.html$")
  ) |>
  distinct(state_slug, text, state_url)

state_links
nrow(state_links)




# Part 1D: Inspect the NPR app page for scripts/data files


# Find script tags
scripts <- xml_find_all(main_doc, "//script")

script_table <- tibble(
  src = xml_attr(scripts, "src"),
  type = xml_attr(scripts, "type"),
  text = str_squish(xml_text(scripts))
)

script_table


# Look only at scripts with src links


script_srcs <- script_table |>
  filter(!is.na(src), src != "") |>
  mutate(
    full_src = if_else(
      str_detect(src, "^https?://"),
      src,
      paste0("https://apps.npr.org/2024-election-results/", src)
    )
  )

script_srcs



# Search the raw HTML for possible data or asset references


possible_data_refs <- str_extract_all(
  main_html,
  "[A-Za-z0-9_./:-]+\\.(json|csv|js|gz)"
)[[1]] |>
  unique() |>
  sort()

possible_data_refs



# Search for words that may reveal app/data structure


search_terms <- c(
  "bop",
  "president",
  "presidential",
  "senate",
  "county",
  "demographic",
  "results",
  "data",
  "json",
  "csv"
)

for (term in search_terms) {
  cat("\n\n====================\n")
  cat("Searching for:", term, "\n")
  cat("====================\n")
  
  matches <- str_extract_all(
    main_html,
    paste0(".{0,80}", term, ".{0,80}")
  )[[1]]
  
  print(head(matches, 20))
}



# Save inspection results


write_csv(state_links, "part1_state_links.csv")
write_csv(script_srcs, "part1_script_sources.csv")

possible_data_refs_df <- tibble(ref = possible_data_refs)
write_csv(possible_data_refs_df, "part1_possible_data_refs.csv")

cat("Saved files:\n")
cat("part1_state_links.csv\n")
cat("part1_script_sources.csv\n")
cat("part1_possible_data_refs.csv\n")


# Part 1E: Download and inspect app.js


app_js_url <- script_srcs |>
  filter(src == "app.js") |>
  pull(full_src)

app_js_url

app_resp <- request(app_js_url) |>
  req_user_agent("STA141B election results assignment") |>
  req_perform()

stopifnot(resp_status(app_resp) == 200)

app_js <- resp_body_string(app_resp)

cat("Number of characters in app.js:", nchar(app_js), "\n")


# Search app.js for data references


app_refs <- str_extract_all(
  app_js,
  "[A-Za-z0-9_./:-]+\\.(json|csv|tsv|gz)"
)[[1]] |>
  unique() |>
  sort()

app_refs



# Search app.js for useful keywords


app_search_terms <- c(
  "bop",
  "president",
  "presidential",
  "senate",
  "county",
  "demographic",
  "demographics",
  "race",
  "state",
  "results",
  "json",
  "csv",
  "api",
  "assets",
  "synced"
)

for (term in app_search_terms) {
  cat("\n\n====================\n")
  cat("Searching app.js for:", term, "\n")
  cat("====================\n")
  
  matches <- str_extract_all(
    app_js,
    paste0(".{0,120}", term, ".{0,120}")
  )[[1]]
  
  print(head(matches, 30))
}


# Save app.js references


app_refs_df <- tibble(ref = app_refs)

write_csv(app_refs_df, "part1_app_js_refs.csv")

cat("Saved file: part1_app_js_refs.csv\n")



# Extract quoted strings from app.js


quoted_strings <- str_extract_all(
  app_js,
  '"[^"]+"|\'[^\']+\''
)[[1]] |>
  str_remove_all("^['\"]|['\"]$") |>
  unique()

interesting_strings <- quoted_strings |>
  keep(~ str_detect(
    .x,
    regex("json|csv|county|demographic|president|senate|results|assets|data|race|state", ignore_case = TRUE)
  )) |>
  sort()

interesting_strings

write_csv(tibble(value = interesting_strings), "part1_interesting_app_strings.csv")


# Part 1F: Download NPR presidential result data


president_url <- "https://apps.npr.org/2024-election-results/data/president.json"
states_url <- "https://apps.npr.org/2024-election-results/data/states.sheet.json"

president_resp <- request(president_url) |>
  req_user_agent("STA141B election results assignment") |>
  req_perform()

states_resp <- request(states_url) |>
  req_user_agent("STA141B election results assignment") |>
  req_perform()

stopifnot(resp_status(president_resp) == 200)
stopifnot(resp_status(states_resp) == 200)

president_json <- resp_body_string(president_resp)
states_json <- resp_body_string(states_resp)

president_data <- fromJSON(president_json, flatten = TRUE)
states_data <- fromJSON(states_json, flatten = TRUE)

names(president_data)


# Inspect presidential data


pres_results <- president_data$results

glimpse(pres_results)
names(pres_results)
nrow(pres_results)


# Build main presidential table


presidential_main_table <- pres_results |>
  mutate(
    rating_group = case_when(
      rating == "likely-d" ~ "Likely Democratic",
      rating == "toss-up" ~ "Competitive States",
      rating == "likely-r" ~ "Likely Republican",
      TRUE ~ rating
    )
  ) |>
  select(
    rating_group,
    state,
    stateName,
    stateAP,
    electoral,
    rating,
    eevp,
    reporting,
    precincts,
    reportingPercent,
    called,
    winnerParty,
    candidates
  )

presidential_main_table


# Unnest candidates into one row per candidate per state

library(tidyr)
presidential_candidates_table <- pres_results |>
  mutate(
    rating_group = case_when(
      rating == "likely-d" ~ "Likely Democratic",
      rating == "toss-up" ~ "Competitive States",
      rating == "likely-r" ~ "Likely Republican",
      TRUE ~ rating
    )
  ) |>
  select(
    rating_group,
    state,
    stateName,
    stateAP,
    electoral,
    rating,
    eevp,
    reportingPercent,
    called,
    winnerParty,
    candidates
  ) |>
  tidyr::unnest(candidates, names_sep = "_")

presidential_candidates_table
write_csv(presidential_main_table, "part1_presidential_main_table.csv")
write_csv(presidential_candidates_table, "part1_presidential_candidates_table.csv")


cat("\nCandidate vote totals nationally from state rows:\n")

print(
  presidential_candidates_table |>
    group_by(candidates_party, candidates_first, candidates_last) |>
    summarise(
      total_votes = sum(candidates_votes, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(desc(total_votes))
)


cat("\nVALIDATION FOR PART 1\n")
cat("----------------------\n")

cat("Number of presidential rows:", nrow(presidential_main_table), "\n")
cat("Number of unique states/districts:", n_distinct(presidential_main_table$state), "\n")

cat("\nCounts by rating group:\n")
print(
  presidential_main_table |>
    count(rating_group)
)

cat("\nElectoral votes by rating group:\n")
print(
  presidential_main_table |>
    group_by(rating_group) |>
    summarise(
      total_electoral_votes = sum(electoral, na.rm = TRUE),
      .groups = "drop"
    )
)

cat("\nElectoral votes by winner party:\n")
print(
  presidential_main_table |>
    group_by(winnerParty) |>
    summarise(
      total_electoral_votes = sum(electoral, na.rm = TRUE),
      states_won = n(),
      .groups = "drop"
    )
)

cat("\nTotal electoral votes in table:\n")
print(sum(presidential_main_table$electoral, na.rm = TRUE))

cat("\nCandidate vote totals nationally from state rows:\n")
print(
  presidential_candidates_table |>
    group_by(candidates_party, candidates_first, candidates_last) |>
    summarise(
      total_votes = sum(candidates_votes, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(desc(total_votes))
)


library(httr2)
library(xml2)
library(jsonlite)
library(dplyr)
library(stringr)
library(tidyr)
library(purrr)
library(tibble)


# 0. Helper functions


safe_get_json <- function(url) {
  resp <- tryCatch(
    request(url) |>
      req_user_agent("STA141B election results assignment") |>
      req_error(is_error = function(resp) FALSE) |>
      req_perform(),
    error = function(e) NULL
  )
  if (is.null(resp))                return(NULL)
  if (resp_status(resp) != 200)     return(NULL)
  tryCatch(fromJSON(resp_body_string(resp), flatten = TRUE),
           error = function(e) NULL)
}

standardize_party <- function(party) {
  case_when(
    party == "Dem" ~ "Dem",
    party == "GOP" ~ "GOP",
    TRUE           ~ "Other"
  )
}

rating_group3 <- function(rating) {
  case_when(
    rating == "likely-d"                          ~ "Likely Democratic",
    rating == "likely-r"                          ~ "Likely Republican",
    rating %in% c("toss-up", "lean-d", "lean-r")  ~ "Competitive States",
    TRUE                                          ~ rating
  )
}

# Some states store county.past_margin.margin as character, others as numeric.
# Coerce everything to character before bind_rows() to avoid type clashes.
normalize_county_columns <- function(df) {
  df |> mutate(across(starts_with("county."), as.character))
}

# After binding, convert demographic columns back to numeric.
convert_county_numeric_columns <- function(df) {
  df |>
    mutate(across(
      any_of(c(
        "county.population", "county.race_total", "county.black_total",
        "county.race_hispanic_total", "county.white_alone",
        "county.hispanic_total", "county.percent_bachelors",
        "county.median_income", "county.percent_black",
        "county.percent_white", "county.percent_hispanic",
        "county.unemployment", "county.past_margin.margin"
      )),
      ~ suppressWarnings(as.numeric(.x))
    ))
}


# 1. Start from NPR elections page


start_url  <- "https://www.npr.org/sections/elections/"
start_resp <- request(start_url) |>
  req_user_agent("STA141B election results assignment") |>
  req_perform()
stopifnot(resp_status(start_resp) == 200)

start_doc   <- read_html(resp_body_string(start_resp))
start_links <- xml_find_all(start_doc, "//a")

npr_links <- tibble(
  text = str_squish(xml_text(start_links)),
  href = xml_attr(start_links, "href")
) |>
  filter(!is.na(href), href != "")

main_url <- npr_links |>
  filter(str_detect(href, "2024-election-results")) |>
  distinct(href) |>
  slice(1) |>
  pull(href)

cat("2024 results link found:\n")
print(main_url)


# 2. Open NPR 2024 election results page


main_resp <- request(main_url) |>
  req_user_agent("STA141B election results assignment") |>
  req_perform()
stopifnot(resp_status(main_resp) == 200)

main_html <- resp_body_string(main_resp)
main_doc  <- read_html(main_html)


# 3. Extract state page links


page_links <- xml_find_all(main_doc, "//a")

link_table <- tibble(
  text = str_squish(xml_text(page_links)),
  href = xml_attr(page_links, "href")
) |>
  filter(!is.na(href), href != "")

state_links <- link_table |>
  filter(str_detect(href, "\\.html$")) |>
  filter(!str_detect(href, "house|senate|governor")) |>
  mutate(
    state_url = if_else(
      str_detect(href, "^https?://"),
      href,
      paste0("https://apps.npr.org/2024-election-results/", href)
    ),
    state_slug = str_remove(href, "\\.html$")
  ) |>
  distinct(state_slug, text, state_url)

cat("\nState links found:", nrow(state_links), "\n")


# 4. Download overall president and senate JSON


base_data_url  <- "https://apps.npr.org/2024-election-results/data/"
president_url  <- paste0(base_data_url, "president.json")
senate_url     <- paste0(base_data_url, "senate.json")
states_url     <- paste0(base_data_url, "states.sheet.json")

president_data <- safe_get_json(president_url)
senate_data    <- safe_get_json(senate_url)
states_data    <- safe_get_json(states_url)

stopifnot(!is.null(president_data))
stopifnot(!is.null(senate_data))
stopifnot(!is.null(states_data))

pres_results   <- president_data$results
senate_results <- senate_data$results


# 5. Question 1: Main presidential table


presidential_main_table <- pres_results |>
  mutate(rating_group = rating_group3(rating)) |>
  select(rating_group, state, stateName, stateAP, electoral, rating,
         eevp, reporting, precincts, reportingPercent,
         certified, called, winnerParty, candidates)

presidential_candidates_table <- presidential_main_table |>
  tidyr::unnest(candidates, names_sep = "_")


# 6. Senate overall table


senate_main_table <- senate_results |>
  mutate(rating_group = rating_group3(rating)) |>
  select(rating_group, state, stateName, stateAP, id, office,
         seatNumber, seat, rating, eevp, reporting, precincts,
         reportingPercent, certified, called, winnerParty,
         previousParty, candidates)

senate_candidates_table <- senate_main_table |>
  tidyr::unnest(candidates, names_sep = "_")


# 7. Presidential county demographics by state


get_presidential_counties <- function(state_abbrev) {
  url <- paste0(base_data_url, "counties/", state_abbrev, "-0.json")
  dat <- safe_get_json(url)
  if (is.null(dat) || is.null(dat$results)) {
    return(tibble(state = state_abbrev, source_url = url,
                  status = "failed"))
  }
  dat$results |>
    normalize_county_columns() |>
    mutate(state = state_abbrev, race_type = "President",
           source_url = url, status = "success")
}

pres_states <- presidential_main_table |> distinct(state) |> pull(state)

presidential_counties_raw <- map_dfr(pres_states,
                                     get_presidential_counties) |>
  convert_county_numeric_columns()

presidential_county_candidates <- presidential_counties_raw |>
  filter(status == "success") |>
  tidyr::unnest(candidates, names_sep = "_")


# 8. Senate county demographics by state/race id


get_senate_counties <- function(state_abbrev, race_id) {
  url <- paste0(base_data_url, "counties/", state_abbrev, "-", race_id, ".json")
  dat <- safe_get_json(url)
  if (is.null(dat) || is.null(dat$results)) {
    return(tibble(state = state_abbrev, race_id = race_id,
                  source_url = url, status = "failed"))
  }
  dat$results |>
    normalize_county_columns() |>
    mutate(state = state_abbrev, race_id = race_id, race_type = "Senate",
           source_url = url, status = "success")
}

senate_races_to_get <- senate_main_table |> distinct(state, race_id = id)

senate_counties_raw <- pmap_dfr(
  list(senate_races_to_get$state, senate_races_to_get$race_id),
  get_senate_counties
) |>
  convert_county_numeric_columns()

senate_county_candidates <- senate_counties_raw |>
  filter(status == "success") |>
  tidyr::unnest(candidates, names_sep = "_")


# 9. Validation: presidential overall vs county totals


pres_overall_validation <- presidential_candidates_table |>
  mutate(party_group = standardize_party(candidates_party)) |>
  group_by(state, stateName, party_group) |>
  summarise(overall_votes = sum(candidates_votes, na.rm = TRUE),
            .groups = "drop")

pres_county_validation <- presidential_county_candidates |>
  mutate(party_group = standardize_party(candidates_party)) |>
  group_by(state, party_group) |>
  summarise(county_total_votes = sum(candidates_votes, na.rm = TRUE),
            .groups = "drop")

presidential_validation <- pres_overall_validation |>
  left_join(pres_county_validation, by = c("state", "party_group")) |>
  mutate(difference = overall_votes - county_total_votes,
         valid      = difference == 0)


# 10. Validation: Senate overall vs county totals


senate_overall_validation <- senate_candidates_table |>
  mutate(party_group = standardize_party(candidates_party)) |>
  group_by(state, stateName, race_id = id, party_group) |>
  summarise(overall_votes = sum(candidates_votes, na.rm = TRUE),
            .groups = "drop")

senate_county_validation <- senate_county_candidates |>
  mutate(party_group = standardize_party(candidates_party)) |>
  group_by(state, race_id, party_group) |>
  summarise(county_total_votes = sum(candidates_votes, na.rm = TRUE),
            .groups = "drop")

senate_validation <- senate_overall_validation |>
  left_join(senate_county_validation,
            by = c("state", "race_id", "party_group")) |>
  mutate(difference = overall_votes - county_total_votes,
         valid      = difference == 0)


# 11. Final summaries -- printed to the R console


cat("\n==============================\n")
cat("QUESTION 1: PRESIDENTIAL MAIN TABLE\n")
cat("==============================\n")

cat("\nRows in presidential main table:",
    nrow(presidential_main_table), "\n")
cat("Unique states/district rows:",
    n_distinct(presidential_main_table$state), "\n")
cat("Total electoral votes:",
    sum(presidential_main_table$electoral, na.rm = TRUE), "\n")

cat("\nCounts by assignment rating group:\n")
print(presidential_main_table |> count(rating_group))

cat("\nElectoral votes by assignment rating group:\n")
print(
  presidential_main_table |>
    group_by(rating_group) |>
    summarise(total_electoral_votes = sum(electoral, na.rm = TRUE),
              .groups = "drop")
)

cat("\nElectoral votes by winner party:\n")
print(
  presidential_main_table |>
    group_by(winnerParty) |>
    summarise(total_electoral_votes   = sum(electoral, na.rm = TRUE),
              states_or_districts_won = n(),
              .groups = "drop")
)

cat("\nNational candidate vote totals (from state rows):\n")
print(
  presidential_candidates_table |>
    group_by(candidates_party, candidates_first, candidates_last) |>
    summarise(total_votes = sum(candidates_votes, na.rm = TRUE),
              .groups = "drop") |>
    arrange(desc(total_votes))
)

cat("\n==============================\n")
cat("QUESTION 2: PRESIDENTIAL COUNTY DATA\n")
cat("==============================\n")

cat("\nStates attempted:", length(pres_states), "\n")

cat("\nPresidential county download status:\n")
print(presidential_counties_raw |> distinct(state, status) |> count(status))

cat("\nPresidential validation summary:\n")
print(presidential_validation |> count(valid))

cat("\nPresidential validation failures:\n")
print(
  presidential_validation |>
    filter(is.na(valid) | valid == FALSE) |>
    arrange(state, party_group)
)

cat("\n==============================\n")
cat("QUESTION 2: SENATE COUNTY DATA\n")
cat("==============================\n")

cat("\nSenate races attempted:", nrow(senate_races_to_get), "\n")

cat("\nSenate county download status:\n")
print(senate_counties_raw |>
        distinct(state, race_id, status) |>
        count(status))

cat("\nSenate validation summary:\n")
print(senate_validation |> count(valid))

cat("\nSenate validation failures:\n")
print(
  senate_validation |>
    filter(is.na(valid) | valid == FALSE) |>
    arrange(state, race_id, party_group)
)


# 12. Master list of all R objects you can inspect


cat("\n==============================\n")
cat("R OBJECTS AVAILABLE FOR INSPECTION\n")
cat("==============================\n")

results <- list(
  state_links                     = state_links,
  presidential_main_table         = presidential_main_table,
  presidential_candidates_table   = presidential_candidates_table,
  senate_main_table               = senate_main_table,
  senate_candidates_table         = senate_candidates_table,
  presidential_counties_raw       = presidential_counties_raw,
  presidential_county_candidates  = presidential_county_candidates,
  senate_counties_raw             = senate_counties_raw,
  senate_county_candidates        = senate_county_candidates,
  presidential_validation         = presidential_validation,
  senate_validation               = senate_validation
)

cat("\nAll results are stored in the list `results` and as individual\n")
cat("variables in your global environment.  Inspect them with e.g.\n")
cat("  View(results$presidential_main_table)\n")
cat("  head(results$presidential_county_candidates)\n")
cat("  results$presidential_validation |> count(valid)\n\n")

cat("Object names and row counts:\n")
print(tibble(
  object = names(results),
  rows   = vapply(results, nrow, integer(1)),
  cols   = vapply(results, ncol, integer(1))
))

