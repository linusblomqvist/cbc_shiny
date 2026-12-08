# packages ---------------------------------------------------------------------
library(tidyverse)
library(janitor)

# read data files --------------------------------------------------------------
species_df_raw <- read_csv("data/20251201_LinusBlomqvis_CBC_Data_Request/20251201_LinusBlomqvis_CBC_Circle_Species_Report.csv")
aba_checklist_raw <- read_csv("data/ABA_Checklist-8.18.csv")
effort_raw <- read_csv("data/20251201_LinusBlomqvis_CBC_Data_Request/20251201_LinusBlomqvis_CBC_Effort_Many_Types_Report.csv")

# years ------------------------------------------------------------------------
# CBC count_yr 1 is the 1900 count. first_year is a placeholder year with no
# data, so graph axes start on a round number. last_year is the latest count
# in the data, so a new data request needs no changes here.
first_year <- 1960
last_year  <- max(1900 - 1 + species_df_raw$count_yr)
years      <- first_year:last_year

if (max(1900 - 1 + effort_raw$count_yr) != last_year) {
  stop("Effort data and species data end in different years")
}

# clean aba_checklist  ---------------------------------------------------------

aba_checklist <- aba_checklist_raw %>%
  slice(4:1295) %>%
  clean_names() %>%
  filter(!is.na(names(.)[2])) %>%
  select(common_name = names(.)[2])

# Splits the ABA checklist (8.18) doesn't have yet. Use the current AOS names,
# as Birds of Santa Barbara County (2026 update) does: it links to this app by
# species name. The raw-data names are mapped in name_fixes below.
aba_checklist <- aba_checklist %>%
  mutate(common_name = recode(common_name,
                              "Whimbrel"       = "Hudsonian Whimbrel",
                              "Yellow Warbler" = "Northern Yellow Warbler"))

# Non-species taxa kept as their own series, as in the old dataset. They
# aren't on the ABA checklist, so insert them there to set their place in the
# taxonomic order: slash taxa and spuhs right after the last of their member
# species, subspecies groups right after their species (and not merged into
# it). All are left out of the species totals, as in the old 4_total_sp.R.
extra_taxa <- tribble(
  ~common_name,                          ~after,
  "Green-winged Teal (Eurasian)",        "Green-winged Teal",
  "Western/Clark's Grebe",               "Clark's Grebe",
  "American/Pacific Golden-Plover",      "Pacific Golden-Plover",
  "Short-billed/Long-billed Dowitcher",  "Long-billed Dowitcher",
  "jaeger sp.",                          "Long-tailed Jaeger",
  "Scripps's/Guadalupe Murrelet",        "Guadalupe Murrelet",
  "Sooty/Short-tailed Shearwater",       "Sooty Shearwater",
  "Rufous/Allen's Hummingbird",          "Allen's Hummingbird",
  "Yellow-bellied/Red-naped Sapsucker",  "Red-naped Sapsucker",
  "Northern Flicker (Yellow-shafted)",   "Northern Flicker",
  "Dark-eyed Junco (Slate-colored)",     "Dark-eyed Junco",
  "Dark-eyed Junco (Gray-headed)",       "Dark-eyed Junco (Slate-colored)",
  "Rose-breasted/Black-headed Grosbeak", "Black-headed Grosbeak"
)

for (i in seq_len(nrow(extra_taxa))) {
  pos <- match(extra_taxa$after[i], aba_checklist$common_name)
  if (is.na(pos)) stop("Not in ABA checklist: ", extra_taxa$after[i])
  aba_checklist <- aba_checklist %>%
    add_row(common_name = extra_taxa$common_name[i], .after = pos)
}

# clean species_df  ------------------------------------------------------------


species_df <- species_df_raw %>%
  type_convert() %>%
  mutate(year = 1900 - 1 + count_yr) %>%
  select(common_name = com_name, year, count = how_many) %>%
  filter(year >= first_year)

# Merge older lumped names and spuhs into the species they now belong to,
# as sum_ssp() did in the old script (scripts/old/1_CBC_data_fcn.R). Without
# this, e.g. California Scrub-Jay would be 0 before 1996 because earlier
# birds were reported as "jay sp.". Targets use the raw-data names, which
# name_fixes below updates (e.g. Western Scrub-Jay -> California Scrub-Jay).
lumped_names <- tibble(
  old_name = c("Glossy/White-faced Ibis",
               "Wilson's/Common Snipe",
               "Pacific-slope/Cordilleran Flycatcher (Western Flycatcher)",
               "Tropical/Couch's Kingbird",
               "Oak/Juniper Titmouse (Plain Titmouse)",
               "Sagebrush/Bell's Sparrow (Sage Sparrow)",
               "Spotted/Eastern Towhee (Rufous-sided Towhee)",
               "jay sp.",
               "Pacific/Winter Wren",
               "towhee sp.",
               "Short-billed Dowitcher",
               # renames only: drop the old names in parentheses, as the old script did
               "American/Pacific Golden-Plover (Lesser Golden-Plover)",
               "Scripps's/Guadalupe Murrelet (Xantus's Murrelet)"),
  new_name = c("White-faced Ibis",
               "Wilson's Snipe",
               "Pacific-slope Flycatcher",
               "Tropical Kingbird",
               "Oak Titmouse",
               "Bell's Sparrow",
               "Spotted Towhee",
               "Western Scrub-Jay",
               "Pacific Wren",
               "California Towhee",
               "Short-billed/Long-billed Dowitcher", # all Short-billed go to the slash taxon, as in the old script
               "American/Pacific Golden-Plover",
               "Scripps's/Guadalupe Murrelet")
)

species_df <- species_df %>%
  left_join(lumped_names, by = c("common_name" = "old_name")) %>%
  mutate(common_name = coalesce(new_name, common_name)) %>%
  select(-new_name)

# Remove spuhs, slash taxa and hybrids, except those kept in extra_taxa
species_df <- species_df %>%
  filter(common_name %in% extra_taxa$common_name |
           !(str_detect(common_name, "sp\\.") |
               str_detect(common_name, "/") |
               str_detect(common_name, "hybrid")))

species_df <- species_df %>%
  mutate(
    species_base = if_else(common_name %in% extra_taxa$common_name,
                           common_name, # subspecies groups kept separate
                           str_replace(common_name, " \\(.*\\)$", ""))
    # e.g. "Bushtit (Pacific)" -> "Bushtit"
  ) %>%
  group_by(year, species_base) %>%   # add other grouping vars here if needed
  summarise(
    count = sum(count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(common_name = species_base)

# Raw-data names that differ from the ABA checklist, paired explicitly so the
# mapping doesn't depend on the order names appear in the data
name_fixes <- tribble(
  ~old_name,                    ~new_name,
  "Black-crowned Night-Heron",  "Black-crowned Night Heron",
  "Herring Gull",               "American Herring Gull",
  "House Wren",                 "Northern House Wren",
  "Mew Gull",                   "Short-billed Gull",
  "Barn Owl",                   "American Barn Owl",
  "African Collared-Dove",      "African Collared-Dove (1969-1994)",
  "Warbling Vireo",             "Western Warbling-Vireo",
  "Cattle Egret",               "Western Cattle-Egret",
  "Northern Goshawk",           "American Goshawk",
  "Thayer's Gull",              "Iceland Gull",
  "Common Ground-Dove",         "Common Ground Dove",
  "Ruddy Ground-Dove",          "Ruddy Ground Dove",
  "Pacific-slope Flycatcher",   "Western Flycatcher",
  "Western Scrub-Jay",          "California Scrub-Jay",
  "Yellow-crowned Night-Heron", "Yellow-crowned Night Heron",
  "Whimbrel",                   "Hudsonian Whimbrel",
  "Yellow Warbler",             "Northern Yellow Warbler"
)

# Stop if a raw name is neither on the checklist nor in name_fixes, since it
# would otherwise be dropped silently in the taxonomic join below
unmatched <- setdiff(unique(species_df$common_name),
                     c(aba_checklist$common_name, name_fixes$old_name))
if (length(unmatched) > 0) {
  stop("Names not in ABA checklist or name_fixes: ", paste(unmatched, collapse = ", "))
}

species_df <- species_df %>%
  left_join(name_fixes, by = c("common_name" = "old_name")) %>%
  mutate(common_name = coalesce(new_name, common_name)) %>%
  select(-new_name)

# species_df in taxonomic order  -----------------------------------------------

species_df <- aba_checklist %>%
  left_join(species_df, 
            by = "common_name",
            relationship = "many-to-many") %>%
  filter(!is.na(count)) %>%
  mutate(common_name = factor(common_name, levels = unique(common_name)))

species_df <- data.frame(year = years) %>%
  left_join(species_df, by = "year")

df <- species_df %>%
  expand(common_name, year) %>%
  left_join(species_df, 
            by = c("year", "common_name"),
            relationship = "many-to-many") %>%
  mutate(count = ifelse(year != first_year & is.na(count), 0, count)) %>%
  mutate(common_name = as.character(common_name),
         common_name = if_else(common_name %in% extra_taxa$common_name,
                               common_name,
                               str_replace(common_name, " \\(.*\\)$", ""))) %>%
  filter(!is.na(common_name)) # drop the empty placeholder rows created by the year join above

# Manually fix apparent errors -------------------------------------------------
# Ported from the pre-2024 script (scripts/old/2_count_by_sp.R), one line per
# fix, with its original comments. Lines starting "# Note:" were added when
# the script moved to the 2025 data request. The erroneous values in that
# request are identical to the old dataset, so every fix still applies.

# Stop if a corrected species is missing from df (e.g. after a name change),
# so a correction can't silently do nothing.
corrected_species <- c("American Crow", "Common Raven", "Northern Flicker (Yellow-shafted)",
                       "Orange-crowned Warbler",
                       "California Thrasher", "White-crowned Sparrow",
                       "Cackling Goose", "Spotted Sandpiper", "Lesser Yellowlegs",
                       "Glaucous Gull", "Vaux's Swift", "Yellow-bellied Sapsucker",
                       "Yellow-bellied/Red-naped Sapsucker", "Manx Shearwater")
missing_species <- setdiff(corrected_species, df$common_name)
if (length(missing_species) > 0) {
  stop("Species to correct not found in df: ", paste(missing_species, collapse = ", "))
}

df$count[df$common_name == "American Crow" & df$year == 1967] <- df$count[df$common_name == "Common Raven" & df$year == 1967]
df$count[df$common_name == "Common Raven" & df$year == 1967] <- NA
# Note: the old script only set Yellow-shafted 1967 to NA. The 230 are moved
# to Northern Flicker instead: Yellow-shafted is 0-1 in all other years, and
# 1967 has no other flicker record (Red-shafted was 270 in 1966, 200 in 1968),
# so they look like Red-shafted entered as Yellow-shafted.
df$count[df$common_name == "Northern Flicker" & df$year == 1967] <- df$count[df$common_name == "Northern Flicker (Yellow-shafted)" & df$year == 1967]
df$count[df$common_name == "Northern Flicker (Yellow-shafted)" & df$year == 1967] <- NA
df$count[df$common_name == "Orange-crowned Warbler" & df$year == 2020] <- 288 # from the local compiler (Audubon data: 0)
df$count[df$common_name == "California Thrasher" & df$year == 1979] <- NA # was 900
df$count[df$common_name == "White-crowned Sparrow" & df$year == 2020] <- 1728 # from the local compiler (Audubon data: 48)
# Note: Cackling Goose is 0 (not a count) in 1961-2003 in both datasets, so
# this turns "none seen" into "no data".
df$count[df$common_name == "Cackling Goose" & df$year %in% 1961:2003] <- NA
df$count[df$common_name == "Spotted Sandpiper" & df$year == 1978] <- NA # Lehman says probably incorrect
df$count[df$common_name == "Lesser Yellowlegs" & df$year == 1971] <- NA # Lehman says probably incorrect
df$count[df$common_name == "Glaucous Gull" & df$year == 1967] <- NA # Lehman doesn't mention this
df$count[df$common_name == "Vaux's Swift" & df$year == 1976] <- NA # Lehman doesn't mention this

df$count[df$common_name == "Yellow-bellied/Red-naped Sapsucker" & df$year %in% 1961:1985] <- df$count[df$common_name == "Yellow-bellied Sapsucker" & df$year %in% 1961:1985]
df$count[df$common_name == "Yellow-bellied Sapsucker" & df$year %in% 1961:1985] <- NA # Lehman only mentions 12 records 1978-1994

df <- df %>%
  filter(common_name != "Manx Shearwater") # No confirmed December records in Lehman

# Drop species with no birds in any year (count-week-only records are
# reported as 0), as cbc_tidy_data_fcn() did in the old script
df <- df %>%
  group_by(common_name) %>%
  filter(any(count > 0, na.rm = TRUE)) %>%
  ungroup()

# Total species by year --------------------------------------------------------
tot_sp_by_year <- df %>%
  filter(!common_name %in% extra_taxa$common_name) %>% # not species; excluded as in old 4_total_sp.R
  filter(!is.na(count), count != 0) %>%
  group_by(year) %>%
  summarize(tot_sp_by_year = n())

tot_sp_df <- data.frame(year = years)

tot_sp_df <- tot_sp_df %>%
  left_join(tot_sp_by_year, by = "year")

# Total individuals by year ----------------------------------------------------

# From the raw data, as in the old 5_total_count.R: every individual reported,
# including spuhs, slash taxa and hybrids, before the corrections above. This
# matches Audubon's raw totals.
tot_count_by_year <- species_df_raw %>%
  type_convert() %>%
  mutate(year = 1900 - 1 + count_yr) %>%
  filter(year >= first_year) %>%
  group_by(year) %>%
  summarize(sum_by_year = sum(how_many, na.rm = TRUE))

tot_count_by_year <- data.frame(year = years) %>%
  left_join(tot_count_by_year, by = "year")

# Effort -----------------------------------------------------------------------

effort_df <- effort_raw %>%
  mutate(year = 1900 - 1 + count_yr) %>%
  filter(year >= first_year) %>%
  group_by(year) %>%
  summarize(hours = sum(hours))

effort_df <- data.frame(year = years) %>%
  left_join(effort_df, by = "year")

# Save -------------------------------------------------------------------------
saveRDS(df, "cbc_shiny/sb_cbc_df.rds")
saveRDS(tot_sp_df, "cbc_shiny/tot_sp_df.rds")
saveRDS(tot_count_by_year, "cbc_shiny/tot_count_by_year.rds")
saveRDS(effort_df, "cbc_shiny/df_effort.rds")
