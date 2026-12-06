R.version
# _                           
# platform       aarch64-apple-darwin20      
# arch           aarch64                     
# os             darwin20                    
# system         aarch64, darwin20           
# status                                     
# major          4                           
# minor          3.2                         
# year           2023                        
# month          10                          
# day            31                          
# svn rev        85441                       
# language       R                           
# version.string R version 4.3.2 (2023-10-31)
# nickname       Eye Holes    

rm(list = ls())

setwd(file.path(here::here(), "robustness", "rural_filter"))  # folder of this robustness check, wherever the repo lives

library(dplyr)
library(tidyr)
library(arrow)
library(stringi)
library(openxlsx2)

################################################################################
# load data
################################################################################

# oa data
file_names <- list.files(
  path = file.path(here::here(), "data/OpenAlex/05_deduplicated"),
  pattern = "^city_works_df_NA_abstr_added_dedup_\\d+\\.parquet\\.zip$",
  full.names = TRUE
)
# Optional: Sort numerically
file_num <- as.numeric(gsub(".*_(\\d+)\\.parquet\\.zip$", "\\1", file_names))
file_names <- file_names[order(file_num)]
df_list <- lapply(file_names, function(zip_path) {
  # Extract to a temporary folder so arrow can seek/read the Parquet footer reliably
  extracted_file <- unzip(zip_path, exdir = tempdir())
  on.exit(unlink(extracted_file)) # Automatically delete temp file once read

  read_parquet(extracted_file[1])
})
oa <- bind_rows(df_list)

# studies per city
clean_places <- read.csv("data/geoparser/clean_places_augmented.csv") %>% as_tibble()
clust_stud_pop <- read.csv("data/clustering_results/cities_by_regional_type_clean.csv")

################################################################################
# prep and transform data
################################################################################

clean_places <- clean_places %>% 
  filter((city_word_match_yes | city_intersects_yes) %in% TRUE) %>%
  mutate(city_id = ifelse(is.na(city_intersection_id), city_word_match_id, city_intersection_id)) %>% 
  select(id, city_id) %>% 
  distinct() 

clean_places <- clean_places %>% 
  left_join(clust_stud_pop, by = "city_id") %>% 
  select(id, city_id, cluster_name, city_name, country, Region)

clean_places_type_region <- clean_places %>% 
  mutate(value = "present") %>%
  pivot_wider(
    names_from = cluster_name,
    values_from = value,
    values_fill = list(value = "absent"),
    names_prefix = "Type: "
  ) %>%
  mutate(value = "present") %>%
  pivot_wider(
    names_from = Region,
    values_from = value,
    values_fill = list(value = "absent"),
    names_prefix = "Region: "
  ) %>%
  group_by(id) %>%
  summarise(across(starts_with("Type:") | starts_with("Region:"), ~ ifelse(any(. == "present"), "present", "absent")))

clean_places_cities_countries <- clean_places %>%
  group_by(id) %>% 
  summarise_at(vars(city_name, city_id, country), .funs = function(x){paste(x, collapse = ", ")}) %>% 
  rename(city_names = city_name, city_ids = city_id, countries = country)

clean_places <- left_join(clean_places_cities_countries, clean_places_type_region, by = "id")

case_studies <- oa %>%
  left_join(clean_places, by = "id") %>%
  filter(!is.na(city_ids)) 

################################################################################
# download specs (e.g. citations)
################################################################################

# library(openalexR)
# article_specs <- oa_fetch(
#   entity = "works",
#   id = case_studies$id,
#   to_publication_date = "2025-03-24",
#   count_only = FALSE,
#   verbose = TRUE,
#   options = list(select = c(
#     "id", "publication_date", "type", "locations",
#     "authorships", "open_access",
#     "concepts", "cited_by_count", "referenced_works", "language"
#   ))
# )
# saveRDS(article_specs, "data/OpenAlex/meta.Rds")
article_specs <- readRDS("data/OpenAlex/meta.Rds")

# library(openalexR)
# article_specs2 <- oa_fetch(
#   entity = "works",
#   id = case_studies$id,
#   to_publication_date = "2025-03-24",
#   count_only = FALSE,
#   verbose = TRUE,
#   options = list(select = c(
#     "doi", "id"
#   ))
# )
# saveRDS(article_specs2, "data/OpenAlex/meta2.Rds")
article_specs2 <- readRDS("data/OpenAlex/meta2.Rds")


################################################################################
# clean and store db
################################################################################

case_studies_clean <- case_studies %>% 
  left_join(article_specs %>% 
              group_by(id) %>% 
              distinct() %>% 
              select(-authorships, -any_repository_has_fulltext, 
                     -is_oa_anywhere, -referenced_works, -concepts), 
            by = "id") %>% 
  left_join(article_specs2, by = "id") %>% 
  select(OpenAlex_article_id = id, publication_year, publication_date, authors, title, abstract = text, cited_by_count,
         type, oa_status, oa_doi = doi, oa_url, language,
         city_names, city_ids, countries, starts_with("Region"), starts_with("Type")
         )
  

# Second sheet: Case study literature
cleaned_case_studies <- case_studies_clean %>%
  mutate(
    abstract = as.character(abstract),
    abstract = iconv(abstract, from = "", to = "UTF-8", sub = "byte"),
    abstract = gsub("[\r\n]", " ", abstract),
    abstract = substr(abstract, 1, 32000),
    abstract = ifelse(is.na(abstract), "", abstract)
  )

# Load the workbook
wb <- wb_load("data/case_selection/case_selection_and_literature.xlsx")

wb$add_worksheet("Case study literature")
wb$add_data(sheet = "Case study literature", x = cleaned_case_studies)

# Save the workbook with both sheets
wb$save("data/case_selection/case_selection_and_literature.xlsx")


