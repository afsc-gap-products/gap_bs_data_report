# Report types ---------------------------------------------------

out.crs <- "EPSG:3338"
in.crs = "+proj=longlat"

report_types <- list(
  "EBS" = list(
    sectname = "EBS-BTS-Report", 
    SURVEY = "eastern Bering Sea", 
    map.area = "bs.south", 
    srvy11 = c("eastern Bering Sea"), 
    srvy1 = "EBS", 
    srvy0 = "BS", # in Oracle
    srvy00 = 98, # EBS
    station_id = akgfmaps::get_survey_stations(
      select.region = "bs.south"),
    extrap.box = c(xmin = -180, xmax = -156, ymin = 54, ymax = 62), 
    strat0 = c("10", "20", "30", "31", "32", "40", "41", "42", "43", "50", "60", "61", "62", "82", "90", 
               "999", "99900"),
    reg_dat = akgfmaps::get_base_layers(
      select.region = "bs.south", 
      set.crs = out.crs)
  ), 
  "NBS" = list(
    sectname = "NBS-BTS-Report", 
    SURVEY = "northern Bering Sea", 
    map.area = "bs.north", 
    srvy11 = "northern Bering Sea", 
    srvy1 = "NBS", 
    srvy0 = "BS", # in Oracle
    srvy00 = 143,
    station_id = akgfmaps::get_survey_stations(
      select.region = "bs.north"),
    extrap.box = c(xmin = -179.5, xmax = -157, ymin = 54, ymax = 68),
    strat0 = c("70", "71", "81", 
               "999", "99902"), 
    reg_dat = akgfmaps::get_base_layers(
      select.region = "bs.north", 
      set.crs = out.crs)
  ), 
  "NEBS" = list(
    sectname = "NEBS-BTS-Report", 
    SURVEY = "eastern and northern Bering Sea",
    map.area = "bs.all", 
    srvy11 = c("eastern Bering Sea", "northern Bering Sea"), 
    srvy1 = c("EBS", "NBS"), 
    srvy0 = "BS", # in Oracle
    srvy00 = c(98, #NBS
               143), # EBS
    station_id = akgfmaps::get_survey_stations(
      select.region = "bs.all"),
    extrap.box = c(xmin = -179.5, xmax = -157, ymin = 54, ymax = 68),
    strat0 = c("10", "20", "30", "31", "32", "40", "41", "42", "43", "50", "60", "61", "62", "82", "90",
               "70", "71", "81", 
               "999", "99900", "99902"), 
    reg_dat = akgfmaps::get_base_layers(
      select.region = "bs.all", 
      set.crs = out.crs)
  )
)


for (ii in 1:length(report_types)) {
  reg_dat <- report_types[[ii]]$reg_dat
  names(reg_dat$akland) <- tolower(names(reg_dat$akland))
  names(reg_dat$survey.area) <- tolower(names(reg_dat$survey.area))
  names(reg_dat$survey.strata) <- tolower(names(reg_dat$survey.strata))
  names(reg_dat$survey.grid) <- tolower(names(reg_dat$survey.grid))
  names(reg_dat$bathymetry) <- tolower(names(reg_dat$bathymetry))
  names(reg_dat$graticule) <- tolower(names(reg_dat$graticule))
  
  # add color to survey.area
  # survey_reg_col <- gray.colors(length(unique(reg_dat$survey.area$survey_definition_id)))
  survey_reg_col <- gray.colors(4)[c(1,3)] # to make sure they are dark and different enough
  survey_reg_col <- survey_reg_col[1:length(unique(reg_dat$survey.area$survey_definition_id))]
  # survey_reg_col <- survey_reg_col[-((length(survey_reg_col)-1):length(survey_reg_col))]
  reg_dat$survey.area <- reg_dat$survey.area|>
    dplyr::mutate(
      srvy = dplyr::case_when(
        survey_definition_id == 98 ~ "EBS", 
        survey_definition_id == 143 ~ "NBS"), 
      color = alpha(colour = survey_reg_col, 0.7), 
      srvy_long = dplyr::case_when(
        srvy == "EBS" ~ "Eastern Bering Sea", 
        srvy == "NBS" ~ "Northern Bering Sea") )
  report_types[[ii]]$reg_dat <- reg_dat
}

a <- report_types[names(report_types) == srvy][[1]]
for (jjj in 1:length(a)) { assign(names(a)[jjj], a[[jjj]]) }

temp <- sf::st_point(c(-169.69, 64.5))|> # -169.698826, 64.599971
  sf::st_sfc(crs = in.crs)|> 
  sf::st_transform(crs = out.crs)|> 
  sf::st_coordinates()|> 
  data.frame() 

reg_dat$place.labels <- dplyr::bind_rows(
  reg_dat$place.labels, 
  data.frame(type = "islands", 
             region = map.area, 
             lab = "Chirikov Basin", 
             x = temp$X, 
             y = temp$Y),
  data.frame(type = "islands", 
             region = "bs.all", 
             lab = "Norton Sound", 
             x = -523269.15, y = 1585082.93),
  data.frame(type = "islands", 
             region = "bs.all", 
             lab = "Bristol Bay", 
             x = -332604.81, y = 849853.22))

reg_dat$survey.grid$stratum <- NULL

plural_surveys <- ifelse(length(srvy1) > 1, "s", "")

# Load data --------------------------------------------------------------------

## Load Documents from Google Drive --------------------------------------------

print("Load google drive data")


if (access_to_internet ) {
  
  # if (access_to_internet) {
  gargle::cred_funs_add(credentials_gce = NULL)
  drive_auth(email="emily.markowitz@noaa.gov")
  
    # googledrive::drive_deauth()
    # googledrive::drive_auth()
    # 2  # Set this to 1 when first running to allow access in subsequent sessions
  # }
  
  id_googledrive <- googledrive::as_id(dir_googledrive)
  
  # Species Covered
  # https://docs.google.com/spreadsheets/d/10Pn3fWkB-Jjcsz4iG7UlR-LXbIVYofy1yHhKkYZhv2M/edit?usp=sharing
  googledrive::drive_download(file = googledrive::as_id("10Pn3fWkB-Jjcsz4iG7UlR-LXbIVYofy1yHhKkYZhv2M"),
                              type = "csv",
                              overwrite = TRUE,
                              path = paste0(dir_out_rawdata, "/species-local-names"))
  
  # Spreadsheets
  # https://drive.google.com/drive/folders/1Vbe_mH5tlnE6eheuiSVAFEnsTJvdQGD_?usp=sharing
  a <- googledrive::drive_ls(path = googledrive::as_id("1Vbe_mH5tlnE6eheuiSVAFEnsTJvdQGD_"), 
                             type = "spreadsheet")
  for (i in 1:nrow(a)){
    googledrive::drive_download(file = googledrive::as_id(a$id[i]), 
                                type = "xlsx", 
                                overwrite = TRUE, 
                                path = paste0(dir_out_rawdata, "/", a$name[i]))
  }
    
    # a <- googledrive::drive_ls(path = id_googledrive,
    #                            type = "png")
  #   for (i in 1:nrow(a)){
  #     googledrive::drive_download(file = googledrive::as_id(a$id[i]),
  #                                 type = "png",
  #                                 overwrite = TRUE,
  #                                 path = paste0(dir_out_rawdata, "/", a$name[i]))
  # }
  
  # Spreadsheets  
  a <- googledrive::drive_ls(path = id_googledrive, 
                             type = "spreadsheet")
  for (i in 1:nrow(a)){
    googledrive::drive_download(file = googledrive::as_id(a$id[i]), 
                                type = "csv", 
                                overwrite = TRUE, 
                                path = paste0(dir_out_rawdata, "/", a$name[i]))
  }
  # Word documents
  a <- googledrive::drive_ls(path = id_googledrive, 
                             type = "document")
  for (i in 1:nrow(a)){
    googledrive::drive_download(file = googledrive::as_id(a$id[i]), 
                                type = "txt",
                                overwrite = TRUE, 
                                path = paste0(dir_out_rawdata, "/", a$name[i], ".txt"))
  }
}
# Make google doc txts into .rmds
txtfiles <- list.files(path = paste0(dir_out_rawdata, "/"), pattern = ".txt")

for (i in 1:length(txtfiles)) {
  print(txtfiles[i])
  
  # get rid of comments
  a <- readLines(con = paste0(dir_out_rawdata, txtfiles[i]), warn = FALSE)
  comment_id <- sapply(X = strsplit(x = a[which(lapply(a, FUN = substr, start = 1, stop = 1) == "[")], 
                                    split = "]", 
                                    fixed = TRUE),"[[",1)
  if (length(comment_id) > 0) {
    comment_id <- paste0(comment_id, "]")
    a <- a[which(lapply(a, FUN = substr, start = 1, stop = 1) != "[")]
    a <- a[which(lapply(a, FUN = substr, start = 1, stop = 1) != "_")]
    for (ii in 1:length(comment_id)){
      a <- gsub(pattern = comment_id[ii], replacement = "", x = a, fixed = TRUE)
    }
  }
  
  # add extra returns because converting this is weird
  b <- c()
  for (ii in 1:length(a)) {
    b <- c(b, a[ii], "")
  }
  
  # write.table(x = b, 
  #             file = paste0(dir_out_rawdata, txtfiles[i]), 
  #             quote = FALSE, 
  #             row.names = FALSE, 
  #             col.names = FALSE, 
  #             append = FALSE)
  
  write.table(x = b, 
              file = paste0(dir_out_rawdata, gsub(txtfiles[i], pattern = ".txt", replacement = ".Rmd")), 
              quote = FALSE, 
              row.names = FALSE, 
              col.names = FALSE, 
              append = FALSE)
  
  # pandoc_convert(input = paste0(dir_out_rawdata, paste(txtfiles[i])),
  #                to = "markdown",
  #                output = paste0(dir_out_rawdata, gsub(txtfiles[i], pattern = ".txt", replacement = ".Rmd")),
  #                citeproc = TRUE) # not sure if this is needed
}

a <- list.files(path = dir_out_rawdata, pattern = ".Rmd", full.names = TRUE)
for (i in 1:length(a)) {
  b <- readLines(con = a[i])
  b <- gsub(pattern = ".Rmd", replacement = ".qmd", x = b)
  b <- gsub(pattern = "\\\\@ref(fig:", replacement = "(#", x = b, fixed = TRUE)
  b <- gsub(pattern = "\\\\@ref(tab:", replacement = "(#", x = b, fixed = TRUE)
  b <- gsub(pattern = "\\@ref(fig:", replacement = "(#", x = b, fixed = TRUE)
  b <- gsub(pattern = "\\@ref(tab:", replacement = "(#", x = b, fixed = TRUE)
  b <- gsub(pattern = "@ref(fig:", replacement = "(#", x = b, fixed = TRUE)
  b <- gsub(pattern = "@ref(tab:", replacement = "(#", x = b, fixed = TRUE)
  writeLines(text = b, con = gsub(pattern = ".Rmd", replacement = ".qmd", x = a[i]), sep = "\n")
}

str_data_changes <- readLines(con = here::here("data", "str_data_changes.txt"))
last_production_run <- readLines(con = here::here("data", "last_production_run.txt"))

# Load Main Oracle Data -------------------------------------------------------

print("Load oracle data")

a <- list.files(path = here::here("data"), 
                full.names = TRUE, recursive = FALSE, pattern = ".csv")

for (i in 1:length(a)){
  b <- readr::read_csv(file = a[i], show_col_types = FALSE)
  b <- janitor::clean_names(b)
  if (names(b)[1] %in% "x1"){
    b$x1<-NULL
  }
  temp <- strsplit(x = a[i], split = "/")
  temp <- gsub(pattern = "\\.csv", replacement = "", x = temp[[1]][length(temp[[1]])])
  assign(x = paste0(temp, "0"), value = b)
}

# Wrangle Data -----------------------------------------------------------------

## spp_info --------------------------------------------------------------------

print("report_spp and spp_info")

spp_info0 <- gap_taxonomy_taxonomic_classification0

names(spp_info0) <- gsub(pattern = "_taxon", replacement = "", x = names(spp_info0))

spp_info <- spp_info0  |> 
  dplyr::filter(active == 1) |> 
  dplyr::mutate(
    taxon = dplyr::case_when(
      species_code <= 31550 ~ "fish", 
      species_code >= 40001 ~ "invert"),
    species = ifelse(id_rank == "species", 
                     stringr::str_replace(pattern = paste0(genus, " "), 
                                          string = species_name, 
                                          replacement = ""), 
                     ""))
# report_name_scientific_ital = paste0(genus, ifelse(is.na(species), "", paste0(" ", species))), 
# report_name_scientific_notital = ifelse(species_name != report_name_scientific_ital, species_name, ""), 
spp_info$used_in_counts <- 
  # dplyr::if_else(
  # ifelse(
  spp_info$species_code %in% #10:99988, 
  find_codes(x = spp_info,  
             col = "species_code", 
             str_not = c(" shells", "empty", "unsorted", "shab"), #, " egg", "unid.", "compound"
             col_str_not = "common_name",
             col_out = "species_code")#, 
#TRUE, FALSE#
# ) # remove " shells", "empty", "unsorted", "shab". May also consider removing " egg", "unid.", "compound"

spp_info <- spp_info |>
  dplyr::distinct()

spp_info <- spp_info |>
  dplyr::mutate(
    species_name0 = species_name, 
    species_name0 = gsub(replacement = "", pattern = " larva", x = species_name0), 
    type = ifelse(grepl(pattern = " ", x = species_name0, fixed = TRUE), "ital", NA), 
    species_name0 = dplyr::if_else(is.na(type == "ital"), species_name0, paste0("*", species_name0, "*")),
    species_name0 = gsub(pattern = " spp.*", replacement = "* spp.", x = species_name0, fixed = TRUE),
    species_name0 = gsub(pattern = " sp.*", replacement = "* sp.", x = species_name0, fixed = TRUE),
    species_name0 = gsub(r"{\s*\([^\)]+\)}","", species_name0)) 

spp_info <- spp_info|>
  dplyr::mutate(species_name_ital = species_name0, 
                common_name = ifelse(common_name == "unsorted shab", "unsorted shelfish, hermits, and associated biomass", common_name),  
                species_name_ital = gsub(replacement = "&&", pattern = "*", x = species_name_ital, fixed = TRUE) )|> #, 
  tidyr::separate(species_name_ital, into = c("temp1", "species_name_ital", "temp2"), sep = "&&")|> 
  dplyr::mutate(species_name_noital = paste0(ifelse(is.na(temp1), "", temp1), ifelse(is.na(temp2), "", temp2)))|> 
  # dplyr::select(-type, -temp, -species_name0, -genus, -species)|> 
  dplyr::mutate(dplyr::across(dplyr::starts_with('species_name_'), ~replace(., is.na(.), "")), 
                species_name_ital = trimws(species_name_ital), 
                species_name_noital = trimws(species_name_noital))

## cruises + maxyr + compareyr -------------------------------------------------

print("cruises + maxyr  + compareyr")

cruises <- gap_products_cruise0 |> 
  dplyr::select(cruise, year, survey_name, vessel_id, survey_definition_id, 
                vessel_name, date_start, date_end, cruisejoin)|> 
  dplyr::filter(year != 2020 & # no surveys happened this year that we care about
                  year >= 1982 &
                  year <= maxyr &
                  survey_definition_id %in% srvy00) |> 
  dplyr::mutate(vess_shape = substr(x = vessel_name, 1,1), 
                vessel_ital = paste0("FV *", stringr::str_to_title(vessel_name), "*"), 
                vessel_name = paste0("FV ", stringr::str_to_title(vessel_name)))|>
  dplyr::left_join(
    y = data.frame(survey_definition_id = c(143, 98, 47), 
                   srvy = c("NBS", "EBS", "GOA"), 
                   srvy_long = c("northern Bering Sea", 
                                 "eastern Bering Sea", 
                                 "Gulf of Alaska"), 
                   srvy_start = c(2010, 1982, NA)), 
    by  = "survey_definition_id")|> 
  dplyr::rename(start_date_cruise = date_start, 
                end_date_cruise = date_end)

cruises_maxyr <- cruises|>
  dplyr::filter(year == maxyr & 
                  survey_definition_id %in% srvy00)

## haul and station ------------------------------------------------------------------------

print("haul and station")

haul <- dplyr::left_join(
  x = cruises |> 
    dplyr::select(cruisejoin, survey_definition_id, year, vessel_id), 
  y = gap_products_haul0, 
  by = "cruisejoin") |>  
  dplyr::mutate(year = as.numeric(format(as.Date(date_time_start, 
                                                 format="%m/%d/%Y"),"%Y")), 
                srvy = dplyr::case_when(
                  survey_definition_id %in% 143 ~ "NBS",
                  survey_definition_id %in% 98 ~ "EBS" ))|>
  dplyr::filter(year <= maxyr &
                  year > 1981 & # abundance_haul == "Y" & 
                  performance >= 0 &
                  !(is.null(station)) &
                  survey_definition_id %in% srvy00 & 
                  haul_type == 3) 

station <- gap_products_old_station0|>
  dplyr::filter(srvy %in% srvy1 &
                  grepl(x = station, pattern = "[A-Z]") &
                  design_year == max(design_year, na.rm = TRUE))|>
  dplyr::select(station, stratum, srvy = srvy)|>
  dplyr::mutate(
    stratum = as.numeric(stratum), 
    survey_definition_id = dplyr::case_when(
      srvy == "NBS" ~ 143, 
      srvy == "EBS" ~ 98 ) )

if (maxyr >= 2024) { # remove corner stations
  station <- station|> 
    dplyr::filter(station == "AZ0504" | grepl(x = station, pattern = "-", fixed = TRUE))
}

# if NBS is not released

cruises_race <- race_data_cruises0 |> 
  dplyr::mutate(year = as.numeric(substr(x = cruise, 1, 4)), 
                srvy = dplyr::case_when(
                  substr(cruise, 6, 6) == 1 ~ "EBS", 
                  substr(cruise, 6, 6) == 2 ~ "NBS"), 
                survey_definition_id = dplyr::case_when(
                  srvy == "EBS" ~ 98, 
                  srvy == "NBS" ~ 143) )|> 
  dplyr::filter(
    year == maxyr &
      vessel_id %in% unique(haul$vessel_id[haul$year == maxyr]) ) 

if (length(cruises_race$data_in_final == "N")>0 | nrow(cruises_race) == 0) {
  haul_missing <- cruises_race|>
    dplyr::distinct()|>
    dplyr::left_join(y = race_data_edit_hauls0, 
                     by = c("cruise_id"))|>
    dplyr::filter(year == maxyr & 
                    abundance_haul == "Y" &
                    haul_type %in% 3 & 
                    data_in_final == "N")|>
    dplyr::select(cruise, year, haul, station, vessel_id, haul_id)|> # , stratum, srvy, survey_definition_id
    dplyr::left_join(y = race_data_edit_events0|> 
                       dplyr::select(haul_id, latitude_dd_start = edit_latitude, longitude_dd_start = edit_longitude), 
                     by = c("haul_id"))|>
    dplyr::left_join(y = station)
  
  haul <- dplyr::bind_rows(haul, haul_missing)
}

haul_maxyr <- haul|> 
  dplyr::filter(year == maxyr)

haul_compareyr <- haul|> 
  dplyr::right_join(data.frame(srvy = names(compareyr), 
                               year = compareyr))

station <- station |> 
  dplyr::full_join(
    y = 
      haul|>  
      dplyr::filter(year == maxyr)|>
      # dplyr::select(station, stratum, latitude_dd_start, longitude_dd_start)|> 
      dplyr::group_by(station, stratum)|> 
      dplyr::summarise(latitude_dd_start = mean(latitude_dd_start, na.rm = TRUE), 
                       longitude_dd_start = mean(longitude_dd_start, na.rm = TRUE))|> 
      dplyr::ungroup(), 
    by = c("stratum", "station"))|> 
  dplyr::mutate(in_maxyr = (station %in% haul_maxyr$station), 
                reg = dplyr::case_when(
                  station %in% c("CC-04", "CC-05", "CC-06", "CC-07", "CC-08", "CC-09", 
                                 "CC-10", "BB-04", "BB-05", "BB-06", "BB-07", "BB-08", 
                                 "BB-09", "BB-10", "AA-04", "AA-05", "AA-06", "AA-07", 
                                 "AA-08", "AA-10", "ZZ-04", "ZZ-05", "Y-04") ~ "Norton Sound")) 

reg_dat$survey.grid <- reg_dat$survey.grid |> 
  dplyr::left_join(station |> 
                     dplyr::select(station, stratum, srvy, survey_definition_id, in_maxyr) )


## cpue ------------------------------------------------------------------------

print("CPUE Design Based Estimates")

# cpue <- 
#   gap_products_cpue0 |> 
#   dplyr::select(hauljoin, species_code, weight_kg, count, area_swept_km2, cpue_kgkm2, cpue_nokm2)  |>
#   dplyr::left_join(y = spp_info |> 
#                      dplyr::select(species_code, common_name, species_name, taxon), 
#                    by = "species_code") |> 
#   dplyr::bind_rows(complex_cpue0 |> 
#                      dplyr::select(species_code, hauljoin, weight_kg, count, cpue_kgkm2, 
#                                    cpue_nokm2, common_name, species_name, taxon) ) |>
#   dplyr::bind_rows(crab_cpue0 |> 
#                      dplyr::select(species_code, count, hauljoin, cpue_kgkm2, 
#                                    cpue_nokm2, common_name, species_name, taxon) |> 
#                      dplyr::mutate(weight_kg = ifelse(count == 0, 0, .01))) |> # TOLEDO
#   dplyr::left_join(haul) |> 
#   dplyr::filter(
#     survey_definition_id %in% srvy00# &
#       # year <= maxyr
#       )  

cpue <- 
  dplyr::bind_rows(
                   crab_cpue0  |> 
                     dplyr::mutate(weight_kg = ifelse(count == 0, 0, .01)), # TOLEDO, 
                   gap_products_cpue0) |> 
  dplyr::select(hauljoin, species_code, weight_kg, count, area_swept_km2, cpue_kgkm2, cpue_nokm2)  |>
  dplyr::left_join(y = spp_info |> 
                     dplyr::select(species_code, common_name, species_name, taxon), 
                   by = "species_code") |> 
  dplyr::bind_rows(complex_cpue0 |> 
  dplyr::select(hauljoin, species_code, weight_kg, count, area_swept_km2, cpue_kgkm2, cpue_nokm2, common_name) ) |>

  dplyr::left_join(haul) |> 
  dplyr::filter(
    survey_definition_id %in% srvy00# &
    # year <= maxyr
  )  


## report_spp ------------------------------------------------------------------

spp_info_maxyr <- spp_info|>
  dplyr::filter(species_code %in%
                  unique(cpue$species_code))

print("report_spp")

report_spp0 <- readr::read_csv(file = paste0(dir_out_rawdata, "/species-local-names.csv"), 
                               skip = 1, 
                               show_col_types = FALSE) 

report_spp <- report_spp0|> 
  dplyr::select(!(dplyr::starts_with(
    ifelse(report_title %in% c("community"), "datar_", "community_"))))|>
  dplyr::select(where(~ !(all(is.na(.)) | all(. == ""))))|> 
  dplyr::select(-questions) 

names(report_spp)[
  grepl(pattern = ifelse(report_title %in% c("community", "nbspres"), "community_", "datar_"), 
        x = names(report_spp))] <- 
  gsub(pattern = ifelse(report_title %in% c("community", "nbspres"), "community_", "datar_"), 
       replacement = "", 
       x = names(report_spp)[
         grepl(pattern = ifelse(report_title %in% c("community", "nbspres"), "community_", "datar_"), 
               x = names(report_spp))])

report_spp <- report_spp |> # Replace NA by FALSE
  dplyr::mutate(dplyr::across(dplyr::starts_with("text_"), ~replace(., is.na(.), FALSE)))|> 
  dplyr::mutate(dplyr::across(dplyr::starts_with("cpue"), ~replace(., is.na(.), FALSE)))|> 
  dplyr::mutate(dplyr::across(dplyr::starts_with("table_"), ~replace(., is.na(.), FALSE)))|> 
  dplyr::mutate(dplyr::across(dplyr::starts_with("plot_"), ~replace(., is.na(.), FALSE)))

## report_spp1 ------------------------------------------------------------------

temp1 <- data.frame()
for (i in 1:nrow(report_spp)){
  temp2 <- eval(expr = parse(text = report_spp$species_code[i]))
  temp1 <- dplyr::bind_rows(temp1, 
                            dplyr::bind_cols(report_spp[i,], 
                                             species_code1 = eval(expr = parse(text = report_spp$species_code[i]))))
}
# temp1$species_code <- temp1$species_code1 

temp1 <- temp1|> 
  dplyr::mutate(taxon = dplyr::case_when(
    species_code1 <= 31550 ~ "fish", 
    species_code1 >= 40001 ~ "invert"))|> 
  dplyr::filter(print_name != "")|> 
  dplyr::mutate(group0 = group)

# all -> other
temp <- unique(temp1$print_name)[grepl(pattern = "all ", 
                                       x = unique(temp1$print_name), 
                                       ignore.case = TRUE)]
temp1$print_name1 <- temp1$print_name

if (length(temp)>0) {
  for (i in 1:length(temp)) {
    temp2 <- intersect(temp1$species_code1[temp1$print_name == temp[i]], 
                       temp1$species_code1[temp1$print_name != temp[i]]) # find which are duplicates 
    if (length(temp2)>0) {
      # and delete them from "all "
      temp1 <- temp1[!(temp1$species_code1 %in% temp2 &
                         temp1$print_name == temp[i]),]
      # and change "all " to "other "
      temp1$print_name[temp1$print_name == temp[i]] <- 
        gsub(pattern = "all ", 
             replacement = "other ", 
             x = temp1$print_name[temp1$print_name == temp[i]], 
             ignore.case = TRUE)
    }
  }
}

report_spp1 <-  
  dplyr::left_join(x = temp1 |> 
                     dplyr::select(-species_code)|> 
                     dplyr::rename(species_code = species_code1),
                   y = spp_info|> 
                     dplyr::select(species_code, genus, species)|> 
                     unique(), 
                   by = "species_code") |> 
  dplyr::mutate(temp = trimws(gsub(pattern = "NA", 
                                   replacement = "", 
                                   paste0(genus, " ", species))), 
                temp = ifelse(temp == " ", "", temp), 
                species_name = dplyr::case_when(
                  group_sci == "BLANK" ~ "",
                  !is.na(group_sci) ~ group_sci, 
                  is.na(group_sci) ~ temp, 
                  TRUE ~ "other"))|>
  dplyr::mutate(temp = trimws(paste0(group_sci, " (", print_name, ")")))|>
  dplyr::mutate(temp = ifelse(temp == "NA ", "", temp))|>
  dplyr::mutate(group = dplyr::case_when(
    is.na(group_sci) ~ temp, 
    TRUE ~ "other"))|>
  dplyr::distinct()|> 
  dplyr::mutate(type = ifelse(
    grepl(pattern = " ", x = species_name, fixed = TRUE),
    "ital", NA))|>
  dplyr::ungroup()|> 
  dplyr::mutate(
    species_name0 = species_name, 
    species_name0 = gsub(replacement = "", pattern = " larva", x = species_name0), 
    species_name1 = species_name, 
    species_name0 = dplyr::if_else(is.na(type == "ital"), species_name0, paste0("*", species_name0, "*")), 
    species_name0 = gsub(pattern = " spp.*", replacement = "* spp.", x = species_name0, fixed = TRUE), 
    species_name0 = gsub(pattern = " sp.*", replacement = "* sp.", x = species_name0, fixed = TRUE), 
    species_name0 = gsub(r"{\s*\([^\)]+\)}","", species_name0), 
    species_name = species_name0) 

report_spp1 <- report_spp1|> 
  dplyr::mutate(species_name_ital = species_name0, 
                species_name_ital = gsub(replacement = "&&", pattern = "*", x = species_name_ital, fixed = TRUE) )|> #, 
  tidyr::separate(species_name_ital, into = c("temp1", "species_name_ital", "temp2"), sep = "&&")|> 
  dplyr::mutate(species_name_noital = paste0(ifelse(is.na(temp1), "", temp1), ifelse(is.na(temp2), "", temp2)))|> 
  dplyr::select(-type, -temp, -species_name0, -genus, -species)|> 
  dplyr::mutate(dplyr::across(dplyr::starts_with('species_name_'), ~replace(., is.na(.), "")), 
                species_name_ital = trimws(species_name_ital), 
                species_name_noital = trimws(species_name_noital)) |>
  dplyr::distinct()

## other var (survey additions, *yrs, etc. -------------------------------------

print("define other vars")

temp <- cruises_race|>
  dplyr::left_join(y = race_data_hauls0)|>
  # dplyr::left_join(y = cruises_race)|>
  dplyr::filter(#year == maxyr &
    survey_definition_id %in% srvy00 &
      # stationid %in% reg_dat$survey.grid$station &
      haul_type %in% c(17, 20, 4))

if (length(cruises_race$data_in_final == "N")>0) {
  haul_missing <- cruises_race|>
    dplyr::distinct()|>
    dplyr::left_join(y = race_data_edit_hauls0, 
                     by = c("cruise_id"))|>
    dplyr::filter(year == maxyr & 
                    # abundance_haul == "Y" &
                    haul_type %in% c(17, 20, 4) & 
                    data_in_final == "N")|>
    dplyr::select(cruise, year, haul, station)|> # , stratum, srvy, survey_definition_id
    dplyr::left_join(y = station)
  
  temp <- dplyr::bind_rows(temp, haul_missing)
}

# temp <- cruises_race|>
#   dplyr::distinct()|>
#   dplyr::left_join(y = race_data_edit_hauls0, 
#                    by = c("cruise_id"))|>
#   dplyr::filter(year == maxyr & 
#                   haul_type %in% c(17, 20))

# temp <- haul|> 
#   # dplyr::left_join(y = cruises_race)|> 
#   dplyr::filter(year == maxyr & 
#                   survey_definition_id %in% srvy00 &
#                   stationid %in% reg_dat$survey.grid$station &
#                   haul_type %in% c(17, 20)) 

# Crab retows
crab_resample <- FALSE
if (sum(unique(temp$haul_type[temp$year == maxyr]) %in% 17) >0) {
  crab_resample <- TRUE
  haul_maxyr_crabretow <- temp|>
    dplyr::filter(haul_type == 17) 
}

# 15/30
tow1530 <- FALSE
if (sum(unique(temp$haul_type[temp$year == maxyr]) %in% c(20, 4)) >0) {
  haul_maxyr_tow1530 <- temp|>
    dplyr::filter(haul_type == c(20, 4), 
                  station %in% report_types$NEBS$station) 
  tow1530 <- ifelse(nrow(haul_maxyr_tow1530)==0, FALSE, TRUE)
}

nbsyr <- gap_products_cruise0|> 
  dplyr::filter(survey_definition_id == 143 & 
                  year <= maxyr)|> 
  dplyr::select(year)|> 
  unique()|> 
  unlist()|> 
  sort(decreasing = FALSE)

# if ("NBS" %in% srvy1) {
#   analysisyrs <- nbsyr
# } else {
  analysisyrs <- gap_products_cruise0|> 
    dplyr::filter(#survey_definition_id == 143 & 
      year <= maxyr)|> 
    dplyr::select(year)|> 
    unique()|> 
    unlist()|> 
    sort(decreasing = FALSE)
  analysisyrs <- analysisyrs[(length(analysisyrs)-5):length(analysisyrs)]
# }

lastyr <- max(haul$year[haul$year != maxyr])

## diversity indices ------------------------------------------------------------

# https://entnemdept.ufl.edu/hodges/protectus/lp_webfolder/9_12_grade/student_handout_1a.pdf 
# Key ecology diversity index formulas include the Shannon Diversity Index (H), which measures uncertainty and considers both richness and evenness, 
# and Simpson's Diversity Index (D or 1-D), which quantifies the probability that two individuals are of the same or different species, respectively. 
# The Shannon index formula is H = -Σ pᵢ ln(pᵢ), while 
# Simpson's index can be calculated as D = Σ (pᵢ)² or often expressed as 1-D for greater intuitive interpretation. 

diversity <- cpue |> 
  dplyr::ungroup() |> 
  dplyr::group_by(hauljoin) |> 
  dplyr::summarise(N = sum(cpue_nokm2, na.rm = TRUE)) |># total number of individuals
  dplyr::ungroup() 

diversity <- cpue |> 
  dplyr::left_join(diversity) |> 
  dplyr::mutate(n = cpue_nokm2, 
                pi = n/N, 
                pi2 = pi^2, 
                lnpi = log(pi), 
                pilnpi = pi*lnpi) 

diversity <- diversity |> 
  dplyr::group_by(hauljoin) |> 
  dplyr::summarise(
    # Shannon Diversity Index 
    shannon = -sum((pilnpi), na.rm = TRUE),  
    # Simpson Diversity Index                
    simpson = 1/sum(pi2, na.rm = TRUE)
  ) |>
  dplyr::ungroup() |> 
  dplyr::mutate(
    shannon_z = ((shannon - mean(shannon, na.rm = TRUE))/sd(shannon, na.rm = TRUE)), 
    simpson_z = ((simpson - mean(simpson, na.rm = TRUE))/sd(simpson, na.rm = TRUE)) 
  ) |> 
  dplyr::right_join(haul |> 
                      dplyr::filter(haul_type ==3) |> 
                      dplyr::select(survey_definition_id, year, hauljoin, 
                                    station, latitude_dd_start, longitude_dd_start) ) |> 
  dplyr::distinct()


## stratum (survey area) -------------------------------------------------------

print("stratum")

stratum <- gap_products_area0|> 
  dplyr::filter(
    survey_definition_id %in% srvy00 &
      area_type == "STRATUM" &
      design_year == strat_yr)|>  
  dplyr::mutate(
    srvy = dplyr::case_when(
      survey_definition_id == 143 ~ "NBS",
      survey_definition_id == 98 ~ "EBS"),
    area_nmi2 = area_km2/3.429904, 
    depth = ifelse(depth_min_m == 1, 
                   paste0(">", depth_max_m), 
                   paste0(depth_min_m, "-", depth_max_m)) )|> 
  dplyr::rename(stratum = area_id)|> 
  dplyr::left_join(
    y = haul_maxyr|> 
      dplyr::distinct(stratum, station)|> 
      dplyr::select(stratum, station)|> 
      dplyr::group_by(stratum)|> 
      dplyr::summarise(stations_completed = length(unique(station)))|> 
      dplyr::select(stratum, stations_completed), 
    by = "stratum")|> 
  dplyr::left_join(
    y = station |> 
      dplyr::select(stratum, station)|> 
      dplyr::group_by(stratum)|> 
      dplyr::summarise(stations_avail = length(unique(station)))|> 
      dplyr::select(stratum, stations_avail), 
    by = "stratum") 

## haul_cruises_vess_ + _maxyr + _compareyr ------------------------------------

print("haul_cruises_vess_ + _maxyr + _compareyr")

haul_cruises_vess <- 
  dplyr::left_join(x = cruises,
                   y = haul|> 
                     dplyr::select(cruisejoin, hauljoin, station, stratum, haul, 
                                   depth_gear_m, duration_hr, distance_fished_km, 
                                   net_width_m, net_height_m, date_time_start)|> 
                     dplyr::group_by(cruisejoin, hauljoin, station, stratum, haul, 
                                     depth_gear_m, duration_hr, distance_fished_km, 
                                     net_width_m, net_height_m)|> 
                     dplyr::summarise(start_date_haul = min(date_time_start),
                                      end_date_haul = max(date_time_start), 
                                      stations_completed = length(unique(station))),
                   by = c("cruisejoin"))|> 
  dplyr::left_join(y = race_data_vessels0|>
                     dplyr::select(vessel_id, length, tonnage), 
                   by = "vessel_id")|> 
  dplyr::rename(length_ft = length)|> 
  dplyr::mutate(length_m = round(length_ft/3.28084, 
                                 digits = 1))|> 
  dplyr::ungroup() 

haul_cruises_vess_maxyr <- haul_cruises_vess|> # temp(cruises_ = cruises_maxyr, haul_ = haul_maxyr) 
  dplyr::filter(format(haul_cruises_vess$start_date_haul, format = "%Y") == maxyr)

haul_cruises_vess_compareyr <- haul_cruises_vess|> # temp(cruises_compareyr, haul_compareyr) 
  dplyr::filter(format(haul_cruises_vess$start_date_haul, format = "%Y") == compareyr)

## catch_haul_cruises_maxyr + maxyr-1-------------------------------------------

print("catch_haul_cruises + _maxyr + _compareyr")

catch_haul_cruises <- 
  dplyr::left_join(
    x = haul|> 
      dplyr::select(cruisejoin, hauljoin, station, stratum, #haul, 
                    date_time_start, 
                    latitude_dd_start, longitude_dd_start, 
                    latitude_dd_end, longitude_dd_start, 
                    depth_gear_m, depth_m, 
                    bottom_temperature_c = gear_temperature_c, surface_temperature_c,
                    performance, 
                    duration_hr, distance_fished_km, net_width_m, net_measured, net_height_m), 
    y = cruises|> 
      dplyr::select(cruisejoin, survey_name, srvy, year, cruise),  
    by = c("cruisejoin"))|> 
  dplyr::left_join(
    y = cpue |> 
      dplyr::select(cruisejoin, hauljoin, species_code, weight_kg, count), 
    by = c("hauljoin", "cruisejoin")) |> 
  dplyr::filter(weight_kg > 0)

catch_haul_cruises_maxyr <- catch_haul_cruises |> 
  dplyr::filter(year == maxyr)

catch_haul_cruises_compareyr <- catch_haul_cruises |> 
  dplyr::right_join(data.frame(srvy = names(compareyr), 
                               year = compareyr))

## vessels ----------------------------------------------------------------------

print("vessels")

vessels <- haul_cruises_vess_maxyr|> 
  dplyr::select(vessel_name, vessel_ital, vessel_id, tonnage,
                length_m, length_ft, vess_shape)|> 
  unique()|> 
  dplyr::mutate(
    img = dplyr::case_when(
    vessel_id == 94 ~ "94_vesteraalen.png", 
    vessel_id == 134 ~ "134_northwestexplorer.png", 
    vessel_id == 162 ~ "162_alaskaknight.png"), 
    company = dplyr::case_when(
      vessel_id == 94 ~ "Vesteraalen LLC", 
      vessel_id == 134 ~ "B&N Fisheries Company", 
      vessel_id == 162 ~ "United States Seafoods"),     
    vess_col = c("grey20", "grey30")) |> 
  dplyr::arrange(vessel_name) 

# if we did not complete all stations: 
if (sum(station$in_maxyr == "FALSE")>0) {
  vessels <- vessels|> 
    dplyr::add_row(
      vessel_id = NA, 
      vessel_name = "Not Surveyed", 
      vessel_ital = "Not Surveyed", 
      vess_shape = "X", 
      vess_col = "grey70") 
}
## haul_cruises + _maxyr + _compareyr ------------------------------------------

print("haul_cruises + _maxyr + _compareyr")

haul_cruises <- 
  dplyr::left_join(
    x = haul_cruises_vess|> 
      dplyr::select(year, survey_name, cruise, srvy_start, 
                    survey_definition_id, srvy, srvy_long, 
                    cruisejoin)|>
      unique(), 
    y = haul_cruises_vess|> 
      dplyr::select("cruise", "stations_completed", 
                    start_date_haul, end_date_haul, 
                    start_date_cruise, end_date_cruise)|> 
      dplyr::group_by(cruise)|> 
      dplyr::summarise(stations_completed = sum(stations_completed), 
                       start_date_haul = min(start_date_haul), 
                       end_date_haul = max(end_date_haul), 
                       start_date_cruise = min(start_date_cruise), 
                       end_date_cruise = max(end_date_cruise))|> 
      dplyr::mutate(start_mo_long = format(start_date_haul, "%B"), 
                    end_mo_long = format(end_date_haul, "%B")),
    by = "cruise") |> 
  dplyr::left_join(
    y = station|> 
      dplyr::group_by(survey_definition_id)|> 
      dplyr::summarise(stations_avail = length(unique(station))),
    by = "survey_definition_id") |> 
  dplyr::left_join(
    y = cruises|> 
      dplyr::select(year, srvy) |>
      unique()|>
      dplyr::count(vars = srvy) |>
      dplyr::rename(yrofsurvey = n, 
                    srvy = vars), 
    by = "srvy") |> 
  dplyr::select(-cruisejoin, -cruise)|>
  dplyr::mutate(stndth = stndth(yrofsurvey)) |> 
  dplyr::arrange(srvy) |> 
  dplyr::mutate(compareyr = compareyr[1]) |>
  dplyr::left_join(
    y = data.frame(
      srvy = srvy1,
      compareyr_ref = ref_compareyr), 
    by = "srvy") |>
  unique()

haul_cruises_maxyr <- haul_cruises|> 
  dplyr::filter(year == maxyr)

haul_cruises_compareyr <- haul_cruises|> 
  dplyr::right_join(data.frame(srvy = names(compareyr), 
                               year = compareyr))

## cpue_haul_cruises_maxyr + maxyr-1-------------------------------------------

print("cpue_haul_cruises + _maxyr + _compareyr")

cpue_haul_cruises <- 
  dplyr::left_join(
    x = haul |> 
      dplyr::select(cruisejoin, hauljoin, station, stratum, #haul, 
                    date_time_start, 
                    latitude_dd_start, longitude_dd_start, 
                    latitude_dd_end, longitude_dd_start, 
                    depth_gear_m, depth_m, 
                    bottom_temperature_c = gear_temperature_c, surface_temperature_c,
                    performance, 
                    duration_hr, distance_fished_km, net_width_m, net_measured, net_height_m), 
    y = cruises |> 
      dplyr::select(cruisejoin, survey_name, srvy, year, cruise),  
    by = c("cruisejoin")) |> 
  dplyr::left_join(
    y = cpue |> 
      dplyr::select(hauljoin, species_code, weight_kg, count), 
    by = c("hauljoin"))

cpue_haul_cruises_maxyr <- cpue_haul_cruises |> 
  dplyr::filter(year == maxyr)

cpue_haul_cruises_compareyr <- cpue_haul_cruises |> 
  dplyr::right_join(data.frame(srvy = names(compareyr), 
                               year = compareyr))

## length_type -----------------------------------------------------------------

print("length_type")

length_type <- race_data_length_types0
length_type$sentancefrag <- c("fork lengths",
                              "lengths from mideye to fork of the tail",
                              "lengths from the tip of snout to hypural plate",
                              "lengths from mideye to hypural plate",
                              "total lengths",
                              "snout to second dorsal lengths",
                              "carapace lengths",
                              "carapace widths",
                              "head lengths",
                              "snout to anal fin origin lengths",
                              "mantle lengths",
                              "posterior of orbital to end of telson lengths",
                              "wingtip to wingtip lengths",
                              "outer tip of rostrum to end of telson lengths",
                              "modal lengths",
                              "frequency of lengths estimated using size composition proportions from adjacent hauls with similar cpue composition")

## lengths ---------------------------------------------------------------------

print("lengths")

# lengths_sap <- dplyr::bind_rows(
#   crab_ebscrab0|>
#     dplyr::filter(!(cruise %in% unique(crab_ebscrab_nbs0$cruise)))|> # there may be some nbs data in the ebs (201002)
#     dplyr::mutate(srvy = "EBS"),
#   crab_ebscrab_nbs0|>
#     dplyr::mutate(srvy = "NBS") )|> 
#   dplyr::group_by(cruise, species_code) |> 
#   dplyr::summarise(frequency = n())|> 
#   dplyr::ungroup()|> 
#   dplyr::right_join(y = cruises|> 
#                       dplyr::select(survey_definition_id, year, cruise)|> 
#                       dplyr::distinct())|> 
#   dplyr::select(-cruise)|> 
#   dplyr::mutate(length_type = dplyr::case_when(
#     species_code %in% c(68541, 68550, 68560) ~ 8,
#     TRUE ~ 7) )

lengths_sap <- 
  sap_lengths0 |>
    dplyr::rename_all(tolower) |> 
  dplyr::group_by(cruisejoin, species_code) |> 
  dplyr::summarise(frequency = sum(frequency, na.rm = TRUE))|> 
  dplyr::ungroup() |> 
  dplyr::right_join(cruises|> 
                      dplyr::select(survey_definition_id, year, cruisejoin)|> 
                      dplyr::distinct())|> 
  dplyr::mutate(length_type = dplyr::case_when(
    species_code %in% c(68541, 68550, 68560) ~ 8,
    TRUE ~ 7) )

# TOLEDO - lengths are missing for 2025! This is a temporary fix
a <- data.frame(unique(lengths_sap[,c("species_code", "survey_definition_id", "length_type")])) |> 
  dplyr::mutate(frequency = 0) |> 
  dplyr::cross_join(cruises_maxyr[,c("cruisejoin", "year")])
lengths_sap <- dplyr::bind_rows(lengths_sap, a)

lengths_gap <- race_data_cruises0 |> 
  dplyr::select(cruise_id, survey_id, vessel_id, cruise)|>
  dplyr::left_join(race_data_surveys0|> 
                     dplyr::select(survey_definition_id, survey_id, year), 
                   by = "survey_id")|> 
  dplyr::left_join(race_data_survey_definitions0, 
                   by = "survey_definition_id")|> 
  dplyr::left_join(race_data_hauls0|> 
                     dplyr::select(cruise_id, haul_id, performance, haul_type), 
                   by = "cruise_id")|>
  dplyr::left_join(race_data_lengths0|> 
                     dplyr::select(length_type, haul_id, length, species_code, frequency), 
                   by = "haul_id")|> 
  dplyr::filter(region == "BS" & 
                  !is.na(species_code) &
                  survey_definition_id %in% srvy00 & 
                  performance >= 0 &
                  haul_type == 3)|>
  dplyr::mutate(species_code = dplyr::case_when(
    species_code == 21721 ~ 21720, 
    species_code == 21741 ~ 21740, 
    TRUE ~ species_code) )|>
  dplyr::group_by(survey_definition_id, species_code, year, length_type)|> 
  dplyr::summarise(frequency = sum(frequency, na.rm = TRUE))|> 
  dplyr::ungroup()

lengths <- dplyr::bind_rows(lengths_gap, lengths_sap)|> 
  dplyr::left_join(cruises |> 
                     dplyr::select(srvy, survey_definition_id)|> 
                     dplyr::distinct() )|> 
  dplyr::left_join(length_type, 
                   by = c("length_type" = "length_type_id"))

lengths_maxyr <- lengths|>
  dplyr::filter(year == maxyr)

## specimen --------------------------------------------------------------------

print("specimen")

specimen <- gap_products_specimen0 |> 
  dplyr::select(hauljoin, species_code, length_mm, sex, age, maturity, 
                specimen_subsample_method, specimen_sample_type)|> 
  dplyr::left_join(
    y = haul|> 
      dplyr::select(hauljoin, cruisejoin, station, stratum),  
    by = c("hauljoin"))|> 
  dplyr::left_join(
    y = cruises|> 
      dplyr::select(cruisejoin, survey_name, srvy, survey_definition_id, year),  
    by = c("cruisejoin")) |> 
  dplyr::filter(!is.na(year))|> 
  dplyr::arrange(desc(year))

specimen_compareyr <- specimen|> 
  dplyr::right_join(data.frame(srvy = names(compareyr), 
                               year = compareyr))

specimen_maxyr <- specimen|> 
  dplyr::filter(year == maxyr)

## temperatures ----------------------------------------------------------------

print("tempertures")

temps_avg_yr <- coldpool::cold_pool_index |> 
  dplyr::select(YEAR, 
                bt = MEAN_GEAR_TEMPERATURE, 
                st = MEAN_SURFACE_TEMPERATURE)|> 
  dplyr::filter(YEAR <= maxyr)|> 
  janitor::clean_names()|> 
  dplyr::arrange(desc(bt)) |>
  dplyr::mutate(warmest_rank = row_number(), # 1:nrow(.), 
                bt_mean = mean(bt, na.rm = TRUE), 
                st_mean = mean(st, na.rm = TRUE), 
                srvy = "EBS", 
                bt_zscore = (bt-bt_mean)/sd(bt, na.rm = TRUE), 
                st_zscore = (st-st_mean)/sd(st, na.rm = TRUE), 
                bt_notsig = (bt_zscore > -1 & bt_zscore < 1), 
                st_notsig = (st_zscore > -1 & st_zscore < 1), 
                bt_above_mean = bt>bt_mean, 
                st_above_mean = st>st_mean, 
                bt_case = dplyr::case_when(
                  # bt_notsig ~ "average", 
                  (bt_notsig & bt_above_mean) ~ "slightly warmer", 
                  (bt_notsig & !bt_above_mean) ~ "slightly colder",
                  (!bt_notsig & bt_above_mean) ~ "warmer", 
                  (!bt_notsig & !bt_above_mean) ~ "colder", 
                  TRUE ~ "the same as"), 
                st_case = dplyr::case_when(
                  (st_notsig & st_above_mean) ~ "slightly warmer", 
                  (st_notsig & !st_above_mean) ~ "slightly colder",
                  (!st_notsig & st_above_mean) ~ "warmer", 
                  (!st_notsig & !st_above_mean) ~ "colder", 
                  TRUE ~ "the same as"), 
                  # st_notsig ~ "average", 
                  # (!st_notsig & st_above_mean) ~ "warmer", 
                  # (!st_notsig & !st_above_mean) ~ "colder"),                   
                case = ifelse(bt_case == st_case, 
                              paste0("both ", bt_case), 
                              paste0("bt ", bt_case, ", st ", st_case)) ) |> 
  dplyr::arrange(srvy, year) 

# calculate the nth year of case
nthyr <- c()
for (ii in 1:length(unique(temps_avg_yr$srvy))){
  temp <- temps_avg_yr|> 
    dplyr::filter(srvy == unique(temps_avg_yr$srvy)[ii])
  for (i in 1:nrow(temp)) {
    if (i == 1) {
      nthyr0 <- 1
    } else if (temp$case[i] != temp$case[i-1]) {
      nthyr0 <- c(nthyr0, 1)
    } else {
      nthyr0 <- c(nthyr0, (nthyr0[length(nthyr0)]+1))
    }
  }
  nthyr <- c(nthyr, nthyr0)
}
temps_avg_yr$nthyr <- nthyr
temps_avg_yr <- temps_avg_yr|> 
  dplyr::arrange(desc(year))

temps_avg_yr_maxyr <- temps_avg_yr|> 
  dplyr::filter(year == maxyr)

temps_avg_yr_abovebelow <- list(
  "above" = 
    temps_avg_yr|> 
    dplyr::filter(srvy == "EBS" & 
                    bt_above_mean == TRUE &
                    year >= 2006)|> # the begining of the last cold stanza
    dplyr::ungroup()|>
    dplyr::arrange(-year)|> 
    dplyr::select(year)|> 
    unlist(),
  "below" = 
    temps_avg_yr|> 
    dplyr::filter(srvy == "EBS" & 
                    bt_above_mean == FALSE &
                    year >= 2006)|>  # the begining of the last cold stanza
    dplyr::ungroup()|>
    dplyr::arrange(-year)|> 
    dplyr::select(year)|> 
    unlist()
)

sebs_layers <- akgfmaps::get_base_layers(select.region = "sebs",
                                         set.crs = out.crs)

coldpool_ebs_bin_area <- coldpool::cold_pool_index|>
  dplyr::rename(year = YEAR) |>
  dplyr::filter(year <= maxyr) |>
  dplyr::mutate(lteminus1 = AREA_LTEMINUS1_KM2,
                lte0 = AREA_LTE0_KM2 - AREA_LTEMINUS1_KM2,
                lte1 = AREA_LTE1_KM2 - AREA_LTE0_KM2,
                lte2 = AREA_LTE2_KM2 - AREA_LTE1_KM2) |>
  dplyr::select(year, lteminus1, lte0, lte1, lte2) |> 
  reshape2::melt(id.vars = "year") |>
  dplyr::mutate(area_km2 = value, 
                variable = factor(variable, 
                                  levels = c( "lte2", "lte1", "lte0", "lteminus1"),
                                  labels = c("\u2264 2\u00b0C", "\u2264 1\u00b0C", "\u2264 0\u00b0C", "\u2264 -1\u00b0C")),
                label = variable, 
                proportion = value/(sebs_layers$survey.area$AREA_M2/1000000), 
                perc = proportion*100)  

coldpool_ebs_total_area <- coldpool_ebs_bin_area |>
  dplyr::group_by(year) |> 
  dplyr::summarise(proportion = sum(proportion, na.rm = TRUE), 
                   perc = sum(perc, na.rm = TRUE), 
                   value = sum(value, na.rm = TRUE), 
                   area_km2 = sum(area_km2, na.rm = TRUE)) |>
  dplyr::arrange(desc(perc)) |> 
  dplyr::mutate(rank = row_number()) |> 
  dplyr::arrange(desc(year))

## sizecomps -------------------------------------------------------------------

print("sizecomp")

sizecomp <- gap_products_sizecomp0 |> 
  dplyr::mutate(
    sex = dplyr::case_when(
      sex == 1 ~ "males", 
      sex == 2 ~ "females", 
      sex == 3 ~ "unsexed")) |>
  dplyr::left_join(spp_info |> 
                     dplyr::select(species_code, taxon, species_name, common_name),
                   by  = "species_code") |> 
  dplyr::bind_rows(
    crab_sizecomp0 |> 
      dplyr::mutate(
        area_id = dplyr::case_when(
          survey_definition_id == 143 ~ 99902, 
          survey_definition_id == 98 ~ 99900)#, 
        # sex = dplyr::case_when(
        #   sex == 3 ~ "unsexed",
        #   sex == 1 ~ "males",
        #   sex == 5 ~ "immature females",
        #   sex == 2 ~ "mature females") 
        ) )  |> 
  dplyr::filter(
    area_id %in% c(99900, 99902) & # 10, 20, 30, 40, 50, 60, 82, 90, 
      survey_definition_id %in% srvy00 &
      year <= maxyr &
      length_mm > 0 & 
      year > 1981 & 
      !is.na(length_mm) & 
      !is.na(population_count) & 
      population_count!= 0) |> 
  dplyr::mutate(
    srvy = dplyr::case_when(
      survey_definition_id == 143 ~ "NBS", 
      survey_definition_id == 98 ~ "EBS"))|> 
  dplyr::select(-area_id)

sizecomp_maxyr <- sizecomp|>
  dplyr::filter(year == maxyr)

sizecomp_compareyr <- sizecomp |>
  dplyr::right_join(data.frame(srvy = names(compareyr), 
                               year = compareyr))

## agecomps -------------------------------------------------------------------

print("agecomps")

agecomp <- gap_products_agecomp0|> # GAP data
  dplyr::filter(
    area_id %in% c(99900, 99902) & # 10, 20, 30, 40, 50, 60, 82, 90, 
      survey_definition_id %in% srvy00 & 
      !is.na(population_count) & 
      population_count > 0 & 
      age > 0)|> 
  dplyr::mutate(
    sex = dplyr::case_when(
      sex == 1 ~ "males", 
      sex == 2 ~ "females", 
      sex == 3 ~ "unsexed"),
    srvy = dplyr::case_when(
      survey_definition_id == 143 ~ "NBS", 
      survey_definition_id == 98 ~ "EBS"))|> 
  dplyr::left_join(y = spp_info|> 
                     dplyr::select(species_code, taxon),
                   by  = "species_code")|> 
  dplyr::select(-area_id)

agecomp_maxyr <- agecomp|>
  dplyr::filter(year == maxyr)

agecomp_compareyr <- agecomp|>
  dplyr::right_join(data.frame(srvy = names(compareyr), 
                               year = compareyr))
## biomass ---------------------------------------------------------------------

print("biomass")

biomass <- gap_products_biomass0 |>
  dplyr::left_join(
    spp_info |> 
      dplyr::select(species_code, common_name, species_name, taxon), 
    by = "species_code") |>  
  dplyr::bind_rows(complex_biomass0 |> 
                     dplyr::mutate(taxon = ifelse(is.na(taxon), "invert", taxon)))  |>
  dplyr::mutate(
    cpue_kgkm2_sd = sqrt(cpue_kgkm2_var), 
    cpue_nokm2_sd = sqrt(cpue_nokm2_var), 
    biomass_sd = sqrt(biomass_var), 
    biomass_up = biomass_mt + (2*biomass_sd), 
    biomass_dw = biomass_mt - (2*biomass_sd), 
    population_sd = sqrt(population_var), 
    population_up = population_count + (2*population_sd), 
    population_dw = population_count - (2*population_sd)) |> 
  dplyr::bind_rows(crab_biomass0 |>
                     dplyr::mutate(
                       area_id = dplyr::case_when(
                         survey_definition_id == 52 ~ 99904, 
                         survey_definition_id == 47 ~ 99903, 
                         survey_definition_id == 143 ~ 99902, 
                         survey_definition_id == 98 ~ 99900)) ) |>  
  unique() |>
  dplyr::mutate(
    srvy = dplyr::case_when(
      survey_definition_id == 47 ~ "GOA", 
      survey_definition_id == 52 ~ "AI", 
      survey_definition_id == 78 ~ "BSS", 
      survey_definition_id == 143 ~ "NBS", 
      survey_definition_id == 98 ~ "EBS"),
    # stratum = ifelse(area_id %in% c(99900, 99902), 999, area_id)
    stratum = area_id, 
    stratum = ifelse(stratum > 900, 999, stratum), 
    biomass_dw = ifelse(biomass_dw < 0, 0, biomass_dw), 
    population_dw = ifelse(population_dw < 0, 0, population_dw)  )

# biomass_allareas <- biomass

biomass <- biomass |> 
  dplyr::filter(
    area_id %in% as.numeric(strat0) &
      survey_definition_id %in% srvy00 &
      n_weight > 0 &
      year > 1981 & 
      year <= maxyr)

biomass_maxyr <- biomass |>
  # dplyr::filter(stratum == 999)|>
  dplyr::filter(year == maxyr)

biomass_compareyr <- biomass|>
  # dplyr::filter(stratum == 999)|>
  dplyr::right_join(data.frame(srvy = names(compareyr), 
                               year = compareyr))
# temp <- spp_info|> 
#   dplyr::filter((species_code >= 40000 &
#                    species_code < 99991) |
#                   (species_code > 1 &
#                      species_code < 35000))|> 
#   dplyr::select(species_code)|> 
#   dplyr::distinct()|>
#   unlist()
# 
# TOLEDO -- Shouldn't have to do this:
# biomass <- biomass|> 
#   dplyr::mutate(
#     taxon = dplyr::case_when(
#       !is.na(taxon) ~ taxon,
#       species_code <= 31550 ~ "fish", 
#       species_code >= 40001 ~ "invert") ) 
# 
# temp <- spp_info|>   # dplyr::filter(species_code %in% c(99991, 99993, 99994, 99997, 99998, 99999, 1)|> 
#   dplyr::filter(!((species_code >= 40000 &
#                      species_code < 99991) |
#                     (species_code > 1 & 
#                        species_code < 35000)) & 
#                   !grepl(x = common_name, pattern = "egg"))|> 
#   dplyr::select(species_code, common_name, species_name) 

total_biomass <- biomass |> 
  dplyr::filter(common_name %in% c("Total fish", "Total invertebrates") &
                  area_id %in% c(99900, 99902) ) |>
  dplyr::mutate(taxon = ifelse(grepl(x = common_name, pattern = "invertebrates"), "invert", "fish")) |> 
  dplyr::group_by(survey_definition_id, year, taxon)|> 
  dplyr::summarise(total = sum(biomass_mt, na.rm = TRUE), 
                   biomass_up = sum(biomass_up, na.rm = TRUE),
                   biomass_dw = sum(biomass_dw, na.rm = TRUE), 
                   population_count = sum(population_count, na.rm = TRUE), 
                   population_up = sum(population_up, na.rm = TRUE),
                   population_dw = sum(population_dw, na.rm = TRUE))|> 
  dplyr::ungroup()|> 
  dplyr::arrange(desc(year), desc(taxon))|> 
  dplyr::left_join(
    y = data.frame(survey_definition_id = report_types$NEBS$srvy00, 
                   srvy = report_types$NEBS$srvy1, 
                   srvy_long = report_types$NEBS$srvy11))

## number_of_taxon --------------------------------------------------------------

# number of taxon by survey
temp <- dplyr::left_join(
  x = cpue_haul_cruises_maxyr|> 
    dplyr::select(srvy, species_code)|> 
    dplyr::distinct(), 
  y = spp_info|> 
    dplyr::filter(used_in_counts)|>
    dplyr::select(species_code, taxon, phylum, family, genus, species, taxon)|>
    dplyr::distinct(), 
  by = "species_code") |> 
  # dplyr::filter(taxon == "fish")|> 
  dplyr::select(species_code, taxon, phylum, family, genus, species, taxon, srvy)|> 
  dplyr::distinct() 

taxon_count <- 
  # by taxon groupings
  temp |> 
  dplyr::filter(!is.na(taxon)) |> 
  dplyr::mutate(species_code = as.character(species_code)) |> 
  tidyr::pivot_longer(cols = c("species_code", "phylum", "family", "genus", "species")) |> 
  # dplyr::select(srvy, taxon, name) |> 
  dplyr::distinct() |> 
  dplyr::group_by(srvy, taxon, name)|> 
  dplyr::summarise(count = n_distinct(value, na.rm = TRUE)) |> 
  dplyr::ungroup() |> 
  # total of all surveys
  dplyr::bind_rows(
    temp |> 
      dplyr::filter(!is.na(taxon)) |> 
      dplyr::mutate(species_code = as.character(species_code)) |> 
      tidyr::pivot_longer(cols = c("species_code", "phylum", "family", "genus", "species")) |> 
      # dplyr::select(srvy, taxon, name) |> 
      dplyr::distinct() |> 
      dplyr::group_by(taxon, name)|> 
      dplyr::summarise(count = n_distinct(value, na.rm = TRUE)) |> 
      dplyr::ungroup() |> 
      dplyr::mutate(srvy = "all") ) |> 
  # total of all surveys across all taxon
  dplyr::bind_rows(
    temp |> 
      # dplyr::filter(!is.na(taxon)) |> 
      dplyr::mutate(species_code = as.character(species_code)) |> 
      tidyr::pivot_longer(cols = c("species_code", "phylum", "family", "genus", "species")) |> 
      # dplyr::select(srvy, taxon, name) |> 
      dplyr::distinct() |> 
      dplyr::group_by(name)|> 
      dplyr::summarise(count = n_distinct(value, na.rm = TRUE)) |> 
      dplyr::ungroup() |> 
      dplyr::mutate(srvy = "all", 
                    taxon = "all") ) |>  
  
  # number of taxon not identified to species
  dplyr::bind_rows(
    temp |> 
      dplyr::filter(is.na(species) | species == "") |> 
      # dplyr::mutate(species_code = as.character(species_code)) |> 
      # tidyr::pivot_longer(cols = c("species_code", "phylum", "family", "genus", "species")) |> 
      # dplyr::select(srvy, taxon, name) |> 
      dplyr::distinct() |> 
      dplyr::mutate(species = "") |> 
      dplyr::group_by(srvy, taxon) |> 
      dplyr::summarise(count = n()) |> 
      dplyr::ungroup() |> 
      dplyr::mutate(name = "species_na") ) |> 
  dplyr::bind_rows(
    temp |> 
      dplyr::filter(is.na(species) | species == "") |> 
      # dplyr::mutate(species_code = as.character(species_code)) |> 
      # tidyr::pivot_longer(cols = c("species_code", "phylum", "family", "genus", "species")) |> 
      # dplyr::select(srvy, taxon, name) |> 
      dplyr::distinct() |> 
      dplyr::mutate(species = "") |> 
      dplyr::group_by(taxon) |> 
      dplyr::summarise(count = n()) |> 
      dplyr::ungroup() |> 
      dplyr::mutate(
        srvy = "all", 
        name = "species_na") ) |> 
  dplyr::left_join(
    data.frame(srvy = srvy1, 
               srvy_long = srvy11))|> 
  dplyr::mutate(count1 = as.character(count)) |>  
  dplyr::mutate(dplyr::across(where(is.numeric), xunits)) |>  
  dplyr::mutate(count1 = as.numeric(count1)) |> 
  dplyr::filter(!is.na(srvy))

