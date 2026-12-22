# clean biomass

clean_biomass <- function(biomass_raw) {
  biomass_raw |>
    janitor::clean_names() |>
    filter(!is.na(site)) |>
    mutate(site = recode(site,
      "GUD" = "Gudmedalen",
      "LAV" = "Lavisdalen",
      "RAM" = "Rambera",
      "ULV" = "Ulvehaugen",
      "SKJ" = "Skjelingahaugen",
      "ALR" = "Alrust",
      "ARH" = "Arhelleren",
      "FAU" = "Fauske",
      "HOG" = "Hogsete",
      "OVS" = "Ovstedalen",
      "VIK" = "Vikesland",
      "VES" = "Veskre"
    )) |>
    pivot_longer(cols = c(bryophytes_g, forbs_g, graminoids_g, lichen_g), names_to = "functional_group", values_to = "biomass") |>
    # remove entries without biomass
    filter(biomass > 0) |>
    mutate(functional_group = case_match(
      functional_group,
      "bryophytes_g" ~ "B",
      "forbs_g" ~ "F",
      "graminoids_g" ~ "G",
      "lichen_g" ~ "L"
    )) |>
    # 1 = functional group was left in the plot (including lichen and controls)
    # 0 = regrowth of a group removed in the original treatment
    mutate(
      remaining = case_when(
        is.na(treatment) ~ NA_integer_,
        functional_group == "L" ~ 1L,
        str_detect(treatment, fixed(functional_group)) ~ 0L,
        TRUE ~ 1L
      ),
      year = 2022,
      blockID = paste0(substr(site, 1, 3), block),
      plotID = paste0(blockID, treatment)
    ) %>%
    funcabization(dat = ., convert_to = "FunCaB") |>
    select(year, siteID = site, blockID, plotID, treatment, functional_group, biomass, remaining, comments) |>
    # Add NA rows for plots not harvested in 2022 (Skj4C forgotten, Fau2GB wrong treatment, Ulv1B lost)
    bind_rows(
      tibble(
        year = 2022,
        siteID = "Skjelingahaugen",
        blockID = "Skj4",
        plotID = "Skj4C",
        treatment = "C",
        functional_group = c("B", "F", "G", "L"),
        biomass = NA_real_,
        remaining = 1L,
        comments = "plot forgotten in 2022"
      ),
      tibble(
        year = 2022,
        siteID = "Fauske",
        blockID = "Fau2",
        plotID = "Fau2GB",
        treatment = "GB",
        functional_group = c("B", "F", "G", "L"),
        biomass = NA_real_,
        remaining = c(0L, 1L, 0L, 1L),
        comments = "No longer analysed due to mistake in 2017"
      ),
      tibble(
        year = 2022,
        siteID = "Ulvehaugen",
        blockID = "Ulv1",
        plotID = "Ulv1B",
        treatment = "B",
        functional_group = c("B", "F", "G", "L"),
        biomass = NA_real_,
        remaining = c(0L, 1L, 1L, 1L),
        comments = "plot lost in 2020"
      )
    )
}



# clean biomass removal 2022

clean_biomass_22 <- function(biomass_22_raw) {

  biomass_22_raw |>
    clean_names() |>
    mutate(
      site = recode(
        site,
        "GUD" = "Gudmedalen",
        "LAV" = "Lavisdalen",
        "RAM" = "Rambera",
        "ULV" = "Ulvehaugen",
        "SKJ" = "Skjelingahaugen",
        "ALR" = "Alrust",
        "ARH" = "Arhelleren",
        "FAU" = "Fauske",
        "HOG" = "Hogsete",
        "OVS" = "Ovstedalen",
        "VIK" = "Vikesland",
        "VES" = "Veskre"
      )
    ) |>
    mutate(
      # use GF (not FG) for treatment and plotID
      treatment = if_else(treatment == "FG", "GF", treatment),
      blockID = paste0(substr(site, 1, 3), block),
      plotID = paste0(blockID, treatment),
      date = as.Date(date),
      temperature_level = dplyr::case_match(
        site,
        "Alrust"          ~ "sub-alpine",
        "Arhelleren"      ~ "boreal",
        "Fauske"          ~ "boreal",
        "Gudmedalen"      ~ "alpine",
        "Hogsete"         ~ "sub-alpine",
        "Lavisdalen"      ~ "alpine",
        "Ovstedalen"      ~ "boreal",
        "Rambera"         ~ "sub-alpine",
        "Skjelingahaugen" ~ "alpine",
        "Ulvehaugen"      ~ "alpine",
        "Veskre"          ~ "sub-alpine",
        "Vikesland"       ~ "boreal",
        .default = NA_character_
      ),
      precipitation_level = dplyr::case_match(
        site,
        "Alrust"          ~ 1,
        "Arhelleren"      ~ 3,
        "Fauske"          ~ 1,
        "Gudmedalen"      ~ 3,
        "Hogsete"         ~ 2,
        "Lavisdalen"      ~ 2,
        "Ovstedalen"      ~ 4,
        "Rambera"         ~ 3,
        "Skjelingahaugen" ~ 4,
        "Ulvehaugen"      ~ 1,
        "Veskre"          ~ 4,
        "Vikesland"       ~ 2,
        .default = NA_real_
      ),
      remark = case_when(
        plotID == "Ulv1B" ~ "plot lost in 2020",
        plotID == "Fau2FGB" & removed_functional_group == "F" & is.na(biomass) ~ "missing biomass",
        TRUE ~ remark
      )
    ) |>
    select(
      year,
      date,
      siteID = site,
      blockID,
      plotID,
      treatment,
      removed_fg = removed_functional_group,
      round,
      biomass,
      temperature_level,
      precipitation_level,
      name,
      remark
    )


}


# clean biomass removal 2015-2021

clean_biomass_removal <- function(biomass_removal_raw) {
  # Ovstedalen 2018 was entered twice (48 identical rows)
  ovs_2018 <- biomass_removal_raw |>
    filter(siteID == "Ovstedalen", year == 2018) |>
    distinct()

  biomass_removal_raw |>
    filter(!(siteID == "Ovstedalen" & year == 2018)) |>
    bind_rows(ovs_2018) |>
    # Hog1XC 2016 has two bryophyte rows and no graminoids,
    # the larger value is relabelled as graminoids
    mutate(
      is_hog1xc_g = plotID == "Hog1XC" &
        year == 2016 &
        removed_fg == "B" &
        biomass == max(biomass[plotID == "Hog1XC" & year == 2016 & removed_fg == "B"]),
      removed_fg = if_else(is_hog1xc_g, "G", removed_fg),
      functional_group = if_else(is_hog1xc_g, "graminoids", functional_group)
    ) |>
    select(-is_hog1xc_g) |>
    # plotID must match treatment (GF, not FG)
    mutate(plotID = paste0(blockID, treatment)) |>
    # Gud12FB and Hog3FB in 2019 had G instead of B / F (likely wrong label)
    # Lav4G (B) and Ram8G (F) in 2019 were mislabelled treatments (should be Lav4B and Ram8F)
    mutate(
      is_gud12fb_g = plotID == "Gud12FB" & year == 2019 & removed_fg == "G",
      is_hog3fb_g = plotID == "Hog3FB" & year == 2019 & removed_fg == "G",
      is_lav4g_b = plotID == "Lav4G" & year == 2019 & removed_fg == "B",
      is_ram8g_f = plotID == "Ram8G" & year == 2019 & removed_fg == "F",
      treatment = case_when(
        is_lav4g_b ~ "B",
        is_ram8g_f ~ "F",
        TRUE ~ treatment
      ),
      plotID = case_when(
        is_lav4g_b ~ "Lav4B",
        is_ram8g_f ~ "Ram8F",
        TRUE ~ plotID
      ),
      removed_fg = case_when(
        is_gud12fb_g ~ "B",
        is_hog3fb_g ~ "F",
        TRUE ~ removed_fg
      ),
      functional_group = case_when(
        is_gud12fb_g ~ "bryophytes",
        is_hog3fb_g ~ "forbs",
        TRUE ~ functional_group
      ),
      remark = case_when(
        is_gud12fb_g | is_hog3fb_g ~ "wrong label in raw data (was G)",
        is_lav4g_b ~ "wrong label in raw data (was Lav4G)",
        is_ram8g_f ~ "wrong label in raw data (was Ram8G)",
        TRUE ~ remark
      )
    ) |>
    select(-is_gud12fb_g, -is_hog3fb_g, -is_lav4g_b, -is_ram8g_f) |>
    # Ovs1B 2019 was cut as FB: drop the F row and move the remark to the B row
    filter(!(plotID == "Ovs1B" & year == 2019 & removed_fg == "F")) |>
    mutate(
      remark = if_else(plotID == "Ovs1B" & year == 2019 & removed_fg == "B", "got cut as FB", remark)
    ) |>
    # Fau2GB received wrong treatment in 2017: set 2019 biomass to NA and add NA rows for 2018, 2020, 2021
    mutate(
      date = if_else(plotID == "Fau2GB" & year == 2019, as.Date(NA), date),
      biomass = if_else(plotID == "Fau2GB" & year == 2019, NA_real_, biomass),
      name = if_else(plotID == "Fau2GB" & year == 2019, NA_character_, name),
      remark = if_else(
        plotID == "Fau2GB" & year == 2019,
        "No longer analysed due to mistake in 2017",
        remark
      )
    ) |>
    bind_rows(
      tidyr::crossing(
        year = c(2018, 2020, 2021),
        removed_fg = c("B", "G")
      ) |>
        mutate(
          date = as.Date(NA),
          siteID = "Fauske",
          blockID = "Fau2",
          plotID = "Fau2GB",
          treatment = "GB",
          round = 1,
          biomass = NA_real_,
          temperature_level = "boreal",
          precipitation_level = 1,
          functional_group = NA_character_,
          name = NA_character_,
          remark = "No longer analysed due to mistake in 2017"
        ),
      # Ulv1B was lost after 2019: add NA rows for 2020 and 2021 matching 2022
      tibble(
        year = c(2020, 2021),
        date = as.Date(NA),
        siteID = "Ulvehaugen",
        blockID = "Ulv1",
        plotID = "Ulv1B",
        treatment = "B",
        removed_fg = "B",
        round = 1,
        biomass = NA_real_,
        temperature_level = "alpine",
        precipitation_level = 1,
        functional_group = NA_character_,
        name = NA_character_,
        remark = "plot lost in 2020"
      ),
      # Lav3FGB 2018 is missing graminoid biomass in raw data: add NA row
      tibble(
        year = 2018,
        date = as.Date("2018-08-14"),
        siteID = "Lavisdalen",
        blockID = "Lav3",
        plotID = "Lav3FGB",
        treatment = "FGB",
        removed_fg = "G",
        round = 1,
        biomass = NA_real_,
        temperature_level = "alpine",
        precipitation_level = 2,
        functional_group = "graminoids",
        name = NA_character_,
        remark = "missing biomass"
      )
    ) |>
    arrange(year, siteID, plotID, round)
}
