library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(purrr)

# ----------------------
# create sibling network 
# ----------------------

siblings <- read_csv("data/fimsData/siblings.csv", show_col_types = FALSE)
parents  <- read_csv("data/fimsData/parent_child.csv", show_col_types = FALSE)

unique_sibsets <- siblings %>%
  rowwise() %>%
  mutate(
    sibs = list(
      c(
        paste0(ER30001, "_", ER30002), # create a string that uniquely identifies the individual
        paste0(c_across(starts_with("ID68_S")), "_",        # create the same string for the individual's siblings
               c_across(starts_with("PN_S")))
      )
    ),
    sibs = list(na.omit(sibs)), # omit N/A values 
    sibs = list(sort(sibs)), # sort values so that all sibling sets will be identical. i.e. if we perform these operations on different individuals in the same sibling set the resulting sorted list will be identical allowing us to avoid duplicates
    SibSetID = paste(sibs, collapse = "|")  # create a string for that sorted set so that we can easily remove duplicates
  ) %>%
  ungroup() %>%
  distinct(SibSetID, .keep_all = TRUE) # only keep the destinct ones


sib_suffixes <- sprintf("%02d", 1:16) # generate suffixes 
sib_cols <- unlist(lapply(sib_suffixes, function(suf) c(paste0("ID68_S", suf), paste0("PN_S", suf)))) # generate column names
sib_cols <- sib_cols[sib_cols %in% names(unique_sibsets)] # reduce the number of sibling columns to the maxiumum sibling network size within the dataset 

unique_sibsets <- unique_sibsets %>%
  select(ER30001, ER30002, all_of(sib_cols)) #only take necessary PN and ID columns

write_csv(unique_sibsets, "data/output/unique_sibling_sets.csv")

# ---------------------------------------------------
# create cousin network using unique sibling networks
# ---------------------------------------------------

get_cousins <- function(ego_id, ego_pn, row) {
  parents_set <- unique_sibsets[row, ] # get the unique sibling set
  
  parent_pairs <- parents_set %>% # turn the wide row of parents into a long data structure
  rename(ID68_S00 = ER30001, PN_S00 = ER30002) %>%
  pivot_longer(
    cols = everything(),
    names_to = ".value",
    names_pattern = "(ID68|PN)_S?\\d*"
  ) %>%
  filter(!is.na(ID68), !is.na(PN))

  kids <- parents %>%
    semi_join(parent_pairs, by = c("G1ID68" = "ID68", "G1PN" = "PN")) %>% # only take the parents from the parent file that are in the current parents set
    select(G2ID68, G2PN) %>%
    distinct() %>%
    mutate(idx_str = str_pad(row_number(), 2, pad = "0")) # give each kid a unique a number so we can put them in columns

    
  tibble( # start building the cousin row by saving the identifier of the sibling used to build the cousin set
    ID68_S = ego_id,
    PN_S   = ego_pn
  ) %>%
  
    bind_cols(
      kids %>%
        pivot_wider(
          names_from = idx_str,
          values_from = c(G2ID68, G2PN),
          names_glue = "{.value}_C{idx_str}",
          names_vary = "slowest"
        ) %>%
        rename_with(~ sub("^G2ID68", "ID68", .x), starts_with("G2ID68")) %>%
        rename_with(~ sub("^G2PN",   "PN",   .x), starts_with("G2PN"))
    )
}

cousin_networks <- map_dfr(seq_len(nrow(unique_sibsets)), function(i) {
  get_cousins(unique_sibsets$ER30001[i], unique_sibsets$ER30002[i], i)
})

write_csv(cousin_networks, "data/output/cousin_networks.csv")


