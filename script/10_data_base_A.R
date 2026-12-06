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

setwd(here::here())  # repo root, wherever the repo lives

library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(sf)
library(arrow)
library(rnaturalearth)
library(showtext)
library(scales)
library(ggpubr)
library(openxlsx2)

##########################
# load and transform data
##########################

# ghsl + clustering data
clust <- read.csv("data/clustering_results/dec_clusters_k4.csv") %>% as_tibble()
ghsl <- read_sf("data/GHS_UCDB_GLOBE_R2024A_V1_0/GHS_UCDB_GLOBE_R2024A_small.gpkg")
ghsl_clean <- read_parquet("data/clustering_data_clean/GHS_UCDB_2024_preproc_2025_04_09_uci_and_nan_imputation_add_vars_included+.parquet")

emissions <- read.csv("data/GHS_UCDB_GLOBE_R2024A_V1_0/emissions.csv")
ml <- read.csv("data/ml_emissions/ml.csv")
extreme <- readxl::read_excel("data/extreme_events/extreme_events_codebook.xlsx", sheet = 2)

# world data
world <- ne_countries(scale = "medium", returnclass = "sf")
bb <- st_read("data/natural_earth/ne_110m_wgs84_bounding_box.shp", quiet = TRUE)  # Natural Earth bounding box, stored in the repo (was: ne_download) 

# IPCC data
cites_ipcc_regions <- read.csv("data/IPCC-WGII-continental-regions_shapefile/cities_ids_with_ipcc_regions.csv")  %>% as_tibble()
ipcc_cont <- st_read("data/IPCC-WGII-continental-regions_shapefile")

# studies per city
clean_places <- read.csv("data/geoparser/clean_places_augmented.csv") %>% as_tibble()

# main vs mixed type
main_mixed <- read.csv("data/clustering_results/type_main_mixed.csv") %>% select(-1) %>% as_tibble() %>% rename(city_id = ID_UC_G0)

# OpenAlex data
file_names <- list.files(
  path = "data/OpenAlex/05_deduplicated",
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

# project to robinson
proj_robin <- "+proj=robin"
ghsl <- st_transform(ghsl, proj_robin)
ipcc_cont <- st_transform(ipcc_cont, proj_robin)
bb <- st_transform(bb, proj_robin)
world <- st_transform(world, proj_robin)

cluster_names <- data.frame(
  consensus_label_majority = 0:3,
  cluster_name = c(
    "Type 2",
    "Type 3",
    "Type 1", 
    "Type 4"
  )) %>% 
  mutate(cluster_name = factor(cluster_name, levels = c("Type 1",
                                                        "Type 2",
                                                        "Type 3",
                                                        "Type 4"))) 

##########################
# custom plotting theme 
##########################

# Load and register a modern font (e.g., Helvetica Neue)
showtext_auto()  # Automatically use showtext for fonts

# Check available fonts
# remotes::install_github("kjhealy/myriad")
# myriad::import_myriad(font_family = "Myriad Pro", silent = F)
theme_SM <- function(){
  theme_light() +   
    theme(panel.grid = element_blank(),
          panel.border = element_rect(colour = "grey50", fill=NA, linewidth=.5),
          strip.placement = "outside",
          # text = element_text(size = 12, family = "Myriad Pro"),
          axis.text.x = element_text(colour = "grey30", angle = 45, hjust = 1, vjust = 1),
          axis.text.y = element_text(colour = "grey30"),
          axis.ticks.length = unit(.2, "cm"),
          axis.ticks = element_line(colour = "grey50", linewidth=.5),
          strip.background = element_rect(fill = "white"),
          strip.text = element_text(colour = "black"),
          strip.clip = "off",
          legend.text = element_text(size = 7),
          legend.key.size = unit(.4, "cm"),
          legend.position = c(0.9,.05),
          legend.margin = margin(rep(2, 4)),
          legend.title = element_blank(),
          legend.justification = c(1, 0),
          legend.background = element_rect(fill="white", 
                                           size=.3, linetype="solid", 
                                           colour ="grey")
    )
}

##########################
# rename ids for easy joins
##########################

ghsl <- ghsl %>% rename(city_id = ID_UC_G0)
ghsl_clean <- ghsl_clean %>% rename(city_id = GHS_urban_area_id)
clust <- clust %>% rename(city_id = GHS_urban_area_id)
cites_ipcc_regions <- cites_ipcc_regions %>% rename(city_id = ID_UC_G0) %>% select(-X)

ghsl <- ghsl %>% 
  mutate(geom = st_centroid(geom))

##########################
# studies per city
##########################

clean_places <- clean_places %>% 
  filter((city_word_match_yes | city_intersects_yes) %in% TRUE) %>%
  filter(id %in% oa$id) %>% # only deduplicated count
  mutate(city_id = ifelse(is.na(city_intersection_id), city_word_match_id, city_intersection_id)) %>% 
  select(id, city_id) %>% 
  distinct() 

n_studies_per_city <- clean_places %>% 
  group_by(city_id) %>% 
  summarise(n_studies = n())

emissions_clean <- emissions %>% 
  as_tibble() %>% 
  select(city_id = ID_UC_G0,
         # GHG, absolute (t CO2-eq)
         emissions_edgar_ghg_total_2022        = EM_GHG_TOT_2022,
         emissions_edgar_ghg_agriculture_2022  = EM_GHG_AGR_2022,
         emissions_edgar_ghg_energy_2022       = EM_GHG_ENE_2022,
         emissions_edgar_ghg_industry_2022     = EM_GHG_IND_2022,
         emissions_edgar_ghg_residential_2022  = EM_GHG_RES_2022,
         emissions_edgar_ghg_transport_2022    = EM_GHG_TRA_2022,
         emissions_edgar_ghg_waste_2022        = EM_GHG_WAS_2022,
         # GHG, sector shares of total
         emissions_edgar_ghg_agriculture_share_2022 = EM_GHG_SAG_2022,
         emissions_edgar_ghg_energy_share_2022      = EM_GHG_SEN_2022,
         emissions_edgar_ghg_industry_share_2022    = EM_GHG_SIN_2022,
         emissions_edgar_ghg_residential_share_2022 = EM_GHG_SRE_2022,
         emissions_edgar_ghg_transport_share_2022   = EM_GHG_STR_2022,
         emissions_edgar_ghg_waste_share_2022       = EM_GHG_SWA_2022,
         # CO2, absolute (t CO2)
         emissions_edgar_co2_total_2022        = EM_CO2_TOT_2022,
         emissions_edgar_co2_agriculture_2022  = EM_CO2_AGR_2022,
         emissions_edgar_co2_energy_2022       = EM_CO2_ENE_2022,
         emissions_edgar_co2_industry_2022     = EM_CO2_IND_2022,
         emissions_edgar_co2_residential_2022  = EM_CO2_RES_2022,
         emissions_edgar_co2_transport_2022    = EM_CO2_TRA_2022,
         emissions_edgar_co2_waste_2022        = EM_CO2_WAS_2022,
         # CO2, sector shares of total
         emissions_edgar_co2_agriculture_share_2022 = EM_CO2_SAG_2022,
         emissions_edgar_co2_energy_share_2022      = EM_CO2_SEN_2022,
         emissions_edgar_co2_industry_share_2022    = EM_CO2_SIN_2022,
         emissions_edgar_co2_residential_share_2022 = EM_CO2_SRE_2022,
         emissions_edgar_co2_transport_share_2022   = EM_CO2_STR_2022,
         emissions_edgar_co2_waste_share_2022       = EM_CO2_SWA_2022)

ml <- ml %>% 
  as_tibble() %>% 
  select(city_id, contains("_pred") &  contains("2022"))

extreme <- extreme %>% 
  select(-city_name, -country, -dist_coast_km)

####################################################
# case selection: prepare data
####################################################

clust_stud_pop <- clust %>% 
  dplyr::select(city_id, consensus_label_majority, starts_with("mean_prob_cluster_")) %>%
  pivot_longer(
    cols = starts_with("mean_prob_cluster_"),
    names_to = "cluster",
    values_to = "probability"
  ) %>%
  mutate(cluster = as.numeric(gsub("mean_prob_cluster_", "", cluster))) %>% 
  filter(consensus_label_majority == cluster) %>% 
  select(city_id, consensus_label_majority, probability) %>% 
  left_join(ghsl %>% as_tibble() %>% select(city_id, GC_POP_TOT_2025, GC_UCN_MAI_2025, GC_CNT_GAD_2025), by = "city_id") %>% 
  left_join(n_studies_per_city, by = "city_id") %>% 
  left_join(cluster_names, by = "consensus_label_majority") %>% 
  mutate(n_studies = ifelse(is.na(n_studies), 0, n_studies)) %>% 
  rename(pop = GC_POP_TOT_2025,
         city_name = GC_UCN_MAI_2025,
         country = GC_CNT_GAD_2025) %>% 
  mutate(pop = round(pop/1000000,3)) %>% 
  left_join(cites_ipcc_regions, by = "city_id")

write.csv(clust_stud_pop, "data/clustering_results/cities_by_regional_type_clean.csv")


################################################################################
# store case selection
################################################################################

# Create a new workbook
wb <- wb_workbook()

wb$save("data/database/case_selection_and_literature.xlsx", overwrite = FALSE)



################################################################################
# city characteristics
################################################################################

clust_prob <- clust %>%
  pivot_longer(
    cols = starts_with("mean_prob_cluster_"),
    names_to = "secondary_cluster",
    names_prefix = "mean_prob_cluster_",
    values_to = "mean_prob"
  ) %>% 
  select(-similarity, -entropy) %>% 
  mutate(secondary_cluster = as.numeric(secondary_cluster)) %>% 
  left_join(cluster_names, by = c("secondary_cluster"="consensus_label_majority")) %>% 
  rename(secondary_cluster_name = cluster_name) %>% 
  left_join(cluster_names, by = c("consensus_label_majority")) %>% 
  select(city_id, mean_prob, secondary_cluster_name, cluster_name)

clust_prob_clean <- clust_prob %>% 
  mutate(secondary_cluster_name = paste0("assignment_probability: ", secondary_cluster_name)) %>% 
  pivot_wider(names_from = "secondary_cluster_name", values_from = "mean_prob") %>% 
  left_join(ghsl, by = "city_id") %>% 
  select(city_id, cluster_name, GC_UCN_MAI_2025, GC_CNT_GAD_2025,
         "assignment_probability: Type 1", 
         "assignment_probability: Type 2", 
         "assignment_probability: Type 3", 
         "assignment_probability: Type 4"
  ) %>% 
  left_join(cites_ipcc_regions, by = "city_id") %>% 
  left_join(ghsl_clean, by = "city_id") %>% 
  left_join(n_studies_per_city, by = "city_id") %>% 
  mutate(n_studies = ifelse(is.na(n_studies), 0, n_studies)) %>% 
  left_join(main_mixed %>% select(-GC_UCN_MAI_2025), by = c("city_id", "cluster_name")) %>% 
  left_join(emissions_clean, by = "city_id") %>% 
  left_join(ml, by = "city_id") %>% 
  left_join(extreme, by = "city_id") %>% 
  select(city_id, city_name = GC_UCN_MAI_2025, 
         country_name = GC_CNT_GAD_2025, region = Region, cluster_name, main_or_mixed_type = main_mixed,
         "assignment_probability: Type 1", 
         "assignment_probability: Type 2", 
         "assignment_probability: Type 3", 
         "assignment_probability: Type 4",
         number_of_studies = n_studies, 
         population = GHS_population, population_growth = GHS_population_growth,
         population_density = GHS_population_density, population_density_growth = GHS_population_density_growth,
         old_pop_relative_to_young = GHS_old_pop, 
         GDP_PPP = GHS_GDP_PPP, GDP_PPP_growth = GHS_GDP_PPP_growth,
         critical_infrastructure = GHS_critical_infra,
         female_gender_index = GHS_female_gender_index, 
         human_development_index = GHS_HDI,
         heating_degree_days = hdd, cooling_degree_days = cdd, 
         colnames(emissions_clean), colnames(ml), colnames(extreme)
         ) %>% 
  mutate(cluster_name = ifelse(main_or_mixed_type == "mixed", "mixed", cluster_name))
  
clust_prob_clean

# Load the workbook
wb <- wb_load("data/database/case_selection_and_literature.xlsx")

wb$add_worksheet("Characteristics and types")
wb$add_data(sheet = "Characteristics and types", x = clust_prob_clean)

# Save the workbook with both sheets
wb$save("data/database/case_selection_and_literature.xlsx")
