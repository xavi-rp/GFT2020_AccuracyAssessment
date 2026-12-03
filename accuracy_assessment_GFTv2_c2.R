
#______________________________________________________________________________________________________________________#
#______________________________________________________________________________________________________________________#
#________                   Global Forest Type (GFT) Map 2020 v2 Accuracy Assessment                              ____#
#________                                                                                                          ____#
#________  Script based on the script used for the GFC 1st assessment, and shared in:                              ____#
#________  https://jeodpp.jrc.ec.europa.eu/ftp/jrc-opendata/FOREST/EUFO/GFC2020_validation/                        ____#
#________  And its revised version in:                                                                             ____#
#________  https://github.com/xavi-rp/GFC2020_2ndAccuracyAssessment/blob/main/accuracy_assessment_GFCV2_xavi.R     ____#
#________                                                                                                          ____#
#______________________________________________________________________________________________________________________#
#______________________________________________________________________________________________________________________#

## The main objective of this script is to run the accuracy assessment on the GFT2020 (v2) 
## using the new version of the validation data set (Collection2 -c2-).


## Setup ####

## libraries
library(mapaccuracy)
library(tidyverse)
library(openxlsx)
library(flextable)
library(officer)
library(sf)
library(rnaturalearth)



# set directories
#setwd("/validation")

dir_assessment2024 <- "/Users/xavi_rp/Documents/JRC_D1/AccuracyAssessment_first/GFC2020_validation/"

dir_Valid_c2 <- "/Users/xavi_rp/Documents/JRC_D1/AccuracyAssessment_Second/geowiki_2026/"

#dir_GFTv1_assessment_c2 <- "/Users/xavi_rp/Documents/JRC_D1/AccuracyAssessment_GFT/GFTv1_assessment_c2/"
dir_GFTv2_assessment_c2 <- "/Users/xavi_rp/Documents/JRC_D1/AccuracyAssessment_GFT/GFTv2_assessment_c2/"




## Loading datasets ####

Valid_c2 <- read.csv(paste0(dir_Valid_c2, "Final_2026_GFC_Validation_Dataset.csv"))
names(Valid_c2)
head(Valid_c2)
nrow(Valid_c2) # 21752

# I need the centroid coordinates
valid_all <- read.csv(paste0(dir_Valid_c2, "AllValidations_2024_2026.csv"))
names(valid_all)


Valid_c2 <- valid_all %>% 
  select(location_id, "X2024_1st_pixel_center_x", "X2024_1st_pixel_center_y") %>% 
  #apply(2, function(x) sum(is.na))
  right_join(Valid_c2, by = "location_id") %>% 
  #nrow() # 21752
  filter(UsedIn_1stAssessment == "yes") #%>% nrow()  # 21612


writeFile <- "yes"
writeFile <- "no"
if(writeFile == "yes"){
  write.csv(Valid_c2, 
            paste0(dir_Valid_c2, "Valid_c2_coords.csv"), 
            row.names = FALSE)
}

  
Valid_c2 <- read.csv(paste0(dir_Valid_c2, "Valid_c2_coords.csv")) 

head(Valid_c2)
names(Valid_c2)
nrow(Valid_c2)  # 21612
table(Valid_c2$forest_class)   # these are the reference
#     Forest   Non-forest 
#       6658        14954 


## _______________________________________
## This dataset is for GEE. There, I'll extract GFT values for each sample using the coordinates of the centroid
## _______________________________________


## Exploring "Valid_c2_coords_GFT2020_V2.csv" (exported from GEE)  ####

dwnld_it <- "yes"
dwnld_it <- "no"

if(dwnld_it == "yes"){
  library(googledrive)
  drive_auth()
  2
  drive_ls() %>% print(n = 30)
  
  drive_download("Valid_c2_coords_GFT2020_V2.csv", 
                 path = paste0(dir_GFTv2_assessment_c2, "Valid_c2_coords_GFT2020_V2.csv"),
                 overwrite = TRUE,
                 verbose = FALSE) %>% with_drive_quiet()
}


## Exploring the dataset

Valid_c2_GFT2020_V22 <- read.csv(paste0(dir_GFTv2_assessment_c2, "Valid_c2_coords_GFT2020_V22.csv"))
Valid_c2_GFT2020_V23 <- read.csv(paste0(dir_GFTv2_assessment_c2, "Valid_c2_coords_GFT2020_V23.csv"))
Valid_c2_GFT2020_V2 <- read.csv(paste0(dir_GFTv2_assessment_c2, "Valid_c2_coords_GFT2020_V2.csv"))

Valid_c2_GFT2020_V2 <- Valid_c2_GFT2020_V2 %>% 
  rename(GFT2020_V2 = Map) #%>% head()

head(Valid_c2_GFT2020_V2)
table(Valid_c2_GFT2020_V2$GFT2020_V2)  # 1: Naturally regenerating forest; 10: Primary forest; 20: Planted/plantation forest
#    1     2    3 
# 2771  3343  601 
# 2819  3040  856
# 3110  3027  578    # These are the GFT values

nrow(Valid_c2_GFT2020_V2)  # 6715
table(Valid_c2_GFT2020_V2$forest_class)
#     Forest  Non-forest 
#       5962         753 (non-forest in the validation dataset, but forest in GFT)
#       5957         758


## Check samples that are forest in the validation dataset, but are not mapped as forest in GFTv22 (696 points like that) 
Valid_c2 %>% 
  filter_out(location_id %in% Valid_c2_GFT2020_V2$location_id) %>% 
  #nrow() # 14897   (14897 + 6715 = 21612)
  #pull(forest_class) %>% table()
#     Forest  Non-forest 
#        696       14201 
  select(location_id, X2024_1st_pixel_center_x, X2024_1st_pixel_center_y, forest_class, type_class) %>% 
  filter(forest_class == "Forest") %>% 
  tail(50)  ## With these coordinates, check in GEE
  


## Merging with those rows from the Validation dataset that are not exported from GEE, and therefore Non-forest in GFT2020v2 

Valid_c2_GFT2020_V2_full <- Valid_c2 %>%
  left_join(
    Valid_c2_GFT2020_V2 %>%
      select(location_id, GFT2020_V2),
    by = "location_id"
  ) 

head(Valid_c2_GFT2020_V2_full)
table(Valid_c2_GFT2020_V2_full$GFT2020_V2)    # 1: Naturally regenerating forest; 10: Primary forest; 20: Planted/plantation forest
#    1     2    3 
# 2771  3343  601  
# 2819  3040  856 
# 3110  3027  578
sum(table(Valid_c2_GFT2020_V2_full$GFT2020_V2))   # 6715  Forest in GFT
sum(is.na(Valid_c2_GFT2020_V2_full$GFT2020_V2))   # 14897 Non-forest in GFT


## Recoding GFT2020_V2 into a binary variable Forest/Non-forest

Valid_c2_GFT2020_V2_full <- Valid_c2_GFT2020_V2_full %>%
  mutate(
    GFT_forest = if_else(
      is.na(GFT2020_V2),
      "Non-Forest",
      "Forest"
    )
  ) #%>% 

head(Valid_c2_GFT2020_V2_full)
table(Valid_c2_GFT2020_V2_full$GFT2020_V2)
table(Valid_c2_GFT2020_V2_full$GFT_forest)
sum(is.na(Valid_c2_GFT2020_V2_full$GFT_forest)) # 0

  
## 2 × 2 confusion matrix comparing the GFC2020 validation reference (forest_class) against the GFT-derived Forest/Non-Forest classification

cm <- Valid_c2_GFT2020_V2_full %>% 
  count(forest_class, GFT_forest) %>%
  rename(ValidC2_forest_class = forest_class) #%>% 
  #pivot_wider(
  #  names_from = GFT_forest,
  #  values_from = n,
  #  values_fill = 0
  #)
cm

p <- ggplot(cm, aes(x = GFT_forest, y = ValidC2_forest_class, fill = n)) +
  geom_tile() +
  geom_text(aes(label = n), size = 6) +
  scale_fill_gradient(low = "#DCEAF7", high = "#08519C") +
  labs(
    x = "GFT2020 V2",
    y = "ValidC2 reference",
    fill = "Samples"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    text = element_text(size = 14)
  )

p

sve_it <- "yes"
sve_it <- "no"
if(sve_it == "yes"){
  ggsave(paste0(dir_GFTv2_assessment_c2, "Valid_C2_GFT2020_V2_Forest_NonForest_confusion_matrix.png"), 
         p, width = 7, height = 6, dpi = 300)
}





## Validation ####

# load the the file with the strata names and count
strata_area <- read.csv(paste0(dir_assessment2024, "strata_size.csv"))

head(strata_area)
nrow(strata_area)   # 149
names(strata_area)   # 'Strata',  'strata_ha'
sort(unique(strata_area$Strata))   # e.g. 1001, etc
length(unique(strata_area$Strata))  # 149 strata, from 1001 to 8226


# load the files with the sample units interpretation and the map values

### GFT_v2_Valid_c2 ####
#scenario_kk <- read.csv(paste0(dir_assessment2024, "combined_scenario_all_GFCV2.csv"), sep = ",", na.strings = c#("NA", "N/A"), stringsAsFactors = FALSE)
#head(scenario_kk)
#
#table(scenario_kk$forest_class_num)
#table(scenario_kk$forest_class)

head(Valid_c2_GFT2020_V2_full)


scenario <- Valid_c2_GFT2020_V2_full %>% 
  rename(pixel_center_x = X2024_1st_pixel_center_x, 
         pixel_center_y = X2024_1st_pixel_center_y, 
         sample_id = X2024_1st_sample_id) %>% 
  mutate(
    forest_class_num = case_when(
      forest_class == "Forest" ~ 1,
      forest_class == "Non-forest" ~ 0,
      is.na(forest_class) ~ 100
    )
  ) %>% 
  select(pixel_center_x, 
         pixel_center_y, 
         sample_id, 
         forest_class_num, 
         type_class,
         strata, GFT2020_V2, gaul)

head(scenario)
table(scenario$forest_class)
table(scenario$forest_class_num)
#     0     1 
# 14954  6658 


names(scenario)   # "pixel_center_x"   "pixel_center_y"   "sample_id"  "forest_class_num"   "strata"   "GFT2020_V2"    "gaul"
nrow(scenario)   # 21612

apply(scenario, 2, function(x) sum(is.na(x)))   # no NAs, except GFT2020_V2 (14897) <- Non-Forest in GFT
sort(unique(scenario$forest_class_num))
head(scenario)


## Strata info ####

# Nh_strata numeric vector. Number of pixels forming each stratum (it's actually the area in ha). It must be named (see details)
head(strata_area)

Nh_strata <- strata_area$strata_ha
names(Nh_strata) <- strata_area$Strata

Nh_strata

head(Nh_strata)
sum(Nh_strata)



## Sample units interpretation and map values ####
dim(scenario)  # 21612, 8
sum(is.na(scenario$strata))  # 0


# drop the sample units with no strata value associated (0 value in the strata column)- 62 sample units
df_dropped <- scenario %>% 
  filter(strata != "0")

dim(df_dropped)


# drop the samples with no assignment (value 100) in the forest_class_num column - 24 samples

df_dropped_2 <- df_dropped %>% 
  filter(forest_class_num != "100")

dim(df_dropped_2)


# drop the samples located outside the FAO GAUL boundaries - 54 additional samples
table(df_dropped_2$gaul)

df_dropped_3 <- df_dropped_2 %>% 
  filter(gaul != "0")

dim(df_dropped_3)  # 21612, 8
head(df_dropped_3)

unique(df_dropped_3$type_class)
unique(df_dropped_3$forest_class_num)
unique(df_dropped_3$GFT2020_V2)  
table(df_dropped_3$type_class)
table(df_dropped_3$forest_class_num)
table(df_dropped_3$GFT2020_V2)
sum(is.na(df_dropped_3$GFT2020_V2))


# Creating a new reference (validation data set c2) forest type variable
df_dropped_3 <- df_dropped_3 %>%
  mutate(
    forest_type = case_when(
      type_class %in% c(
        "no trees or shrubs present",
        "trees outside forest",
        "trees inside forest",
        "other wooded land",
        "trees for agricultural use",
        "trees in urban areas"
      ) ~ 0,
      type_class == "Naturally regenerating forest" ~ 1,
      type_class == "Planted or plantation forest" ~ 2
    )
  )
head(df_dropped_3)
sum(is.na(df_dropped_3$forest_type)) # 0
table(df_dropped_3$forest_type)
#     0     1 (natural)     2 (planted)
# 14954  6100             558 


# Creating the correspondent GFT forest type variable
unique(df_dropped_3$GFT2020_V2)    # 1  2 NA  3    ¡¡Attention!! 
                                    # 1: Natural; 2: Primary; 3: Planted
                                    #This is different from:
                                    # 1: Naturally regenerating forest; 10: Primary forest; 20: Planted/plantation forest

df_dropped_3 <- df_dropped_3 %>%
  mutate(
    GFT_type = case_when(
      GFT2020_V2 %in% c(1, 10) ~ 1,
      #GFT2020_V2 %in% c(1, 2) ~ 1,   # "Naturally regenerating forest"
      GFT2020_V2 == 20 ~ 2,
      #GFT2020_V2 == 3 ~ 2,      # "Planted or plantation forest"
      is.na(GFT2020_V2) ~ 0
    )
  )

head(df_dropped_3)
sum(is.na(df_dropped_3$GFT_type)) # 0
table(df_dropped_3$GFT_type)
#     0     1     2 
# 14897  6114   601       (6114 + 601 = 6715)
# 14897  5859   856      (5859 +  856 = 6715)
# 14897  6137   578      (6137  + 578 = 6715)

addmargins(
  table(
  Reference = df_dropped_3$forest_type,
  GFT = df_dropped_3$GFT_type
  )
)



# clean dataset
map_ref_values <- df_dropped_3
head(map_ref_values)
nrow(map_ref_values)  # 21612






## Analysis ####

#??stehman2014


# s character vector. Strata class labels. The object will be coerced to factor.
s <- map_ref_values$strata
sum(is.na(s)) # 0
table(s)


# r character vector. Reference class labels (validation dataset). The object will be coerced to factor.
r <- map_ref_values$forest_type
head(r)
table(r)


# m character vector. Map class labels (results of the model: GFC2020_vX -- v2 in this case). The object will be coerced to factor.
m <- map_ref_values$GFT_type
table(m)


# need to indicate the order for the labels of the matrix (0: Non-forest; 1: Natural/Primary; 2: Planted/Plantation.
order <- c(0, 1, 2)  

scenario_AA <- stehman2014(s,           # Strata class labels
                           r,           # Reference class labels (validation dataset)
                           m,           # Map class labels (results of the model: GFT2020_vX)
                           Nh_strata,   # Number of pixels forming each stratum (it's actually the area in ha) 
                           margins = TRUE,
                           order)

scenario_AA


### Results ####

## Overall accuracy
scenario_AA$OA   # 0.9154376 (v1)    # 0.9204583 (v22)   # 0.9146583   # 0.9199716 (v2)
round(scenario_AA$OA, 3)   # 0.915 (v1)   # 0.92 (v22)   # 0.915       # 0.92 (v2)


## User's accuracy of the 3 classes. Related to the Commission Error (False positives)
scenario_AA$UA

#  0 (Non-For)     1 (Natural)     2 (planted) 
#    0.9548987       0.8529271       0.4267526   (v1)
#    0.9567393       0.8608549       0.4900897   (v22)
#    0.9567393       0.8627296       0.3701750   (v23)
#    0.9565429       0.8571583       0.5145321   (v2)


1 - scenario_AA$UA#[2]

# 0            1            2 
# 0.04510134   0.14707287   0.57324737   (v1)
# 0.04326069   0.13914509   0.50991034   (v22)
# 0.04326069   0.13727038   0.62982500   (v23)
# 0.04345707   0.14284173   0.48546788    (v2)

# Commission Error (Non-forest) = 0.043
# Commission Error (Natural)    = 0.139
# Commission Error (Planted)    = 0.510
# The estimated commission error for the Naturally regenerating Forest class was 13.9%, indicating that  
# approximately 14% of the area mapped as Naturally regenerating Forest is estimated to correspond  
# to other reference classes (Non-forest or Planted/plantation forest).

# More than half of the area mapped by GFT as Planted/plantation (51.0%) is estimated to belong to another reference class.



## GFCv2 (just for comparison)
#           0            1 
#  0.03692525   0.17995405     # GFCv2 Commission Error (forest)      = 0.17995405
                               # GFCv2 Commission Error (Non-forest)  = 0.037 
                               # (about 3.7% of the area (or pixels) mapped as Non-forest is 
                               # estimated to actually be Forest.)





## Producer's accuracy. Related to Omission Error (False Negatives)
scenario_AA$PA

#         0           1            2
# 0.9433225   0.8672492    0.5314436   (v1)
# 0.9454968   0.8764440    0.5896996   (v22)
# 0.9454968   0.8527418    0.6525456   (v23)
# 0.9447583 0.8766577 0.5876816   (v2)

print(paste0("Ommission Error (Non-forest) = ",
             round((1 - scenario_AA$PA[1]), 3)))  # An estimated 5.5% of the pixels that are truly Non-forest were mapped as one of the forest classes.


print(paste0("Ommission Error (Naturally Regenerating Forest) = ",
             round((1 - scenario_AA$PA[2]), 3)))  # An estimated 12.3% of the pixels that are truly Naturally Regenerating Forest were mapped as
                                                  # either  Planted Forest or Non-Forest.

print(paste0("Ommission Error (Planted / Plantation Forest) = ",
             round((1 - scenario_AA$PA[3]), 3)))  # An estimated 41.2% of the pixels that are truly Planted / Plantation Forest were mapped as
                                                  # either Naturally Regenerating Forest or Non-Forest.


## Conclusion:
## 



## Standard error of OA
scenario_AA$SEoa    # 0.002206576  (v1)   # 0.002153482 (v22)     # 0.002211926 (v23)   # 0.002160299
round(((1.96*scenario_AA$SEoa)*100), 1)   # 0.4 (v1)    # 0.4 (v22)  # 0.4 (v23)        # 0.4 (v2)


## Standard error of UA
scenario_AA$SEua
#           0             1             2
# 0.002035794   0.005266056   0.023853870  (v1)
# 0.001992986   0.005149457   0.025435797  (v22)
# 0.001992986   0.005236344   0.019623833  (v23)
# 0.001995071 0.005196254 0.026215638   (v2)

## standard error of PA
scenario_AA$SEpa
#           0             1             2
# 0.002195413   0.005055741   0.027248449   (v1)
# 0.002159963   0.004923236   0.027276957   (v22)
# 0.002159963   0.005222132   0.027181595   (v23)
# 0.002176235 0.004916196 0.027269221    (v2)


## Proportion of area 
scenario_AA$area
#         0             1              2
# 0.70013412   0.28475867     0.01510722   (v1)
# 0.70013412   0.28475867     0.01510722   (v22)
# 0.70013412 0.28475867 0.01510722    (v2)


## standard error of area proportion
scenario_AA$SEa
#            0               1               2
#  0.003123383     0.003097202     0.000791796   (v1)
#  0.003123383     0.003097202     0.000791796   (v22)
#  0.70013412      0.28475867      0.01510722    (v23)
#  0.003123383 0.003097202 0.000791796   (v2)



## Confusion error (area proportion). Rows and columns represent map and reference class labels, respectively.
## It is the area-adjusted error matrix: each cell is the estimated proportion of the total assessed area, not the number of validation samples.
scenario_AA$matrix

#                                 Reference (validation)    V1
#                        0           1            2         sum  
#    G |  0    0.660452257  0.02895764  0.002236540  0.69164644
#    F |  1    0.037741473  0.24695673  0.004842043  0.28954025
#    T |  2    0.001940385  0.00884430  0.008028633  0.01881332
#         sum  0.700134115  0.28475867  0.015107215  1.00000000

#                                 Reference (validation)    V22
#                        0           1            2         sum  
#    G |  0    0.661974573  0.028324659  0.001607713  0.69190695
#    F |  1    0.035749511  0.249575027  0.004590783  0.28991532
#    T |  2    0.002410032  0.006858983  0.008908720  0.01817773
#         sum  0.700134115  0.284758669  0.015107215  1.00000000


#                                 Reference (validation)    V23
#                      0          1           2        sum
#    G |  0      0.661974573 0.02832466 0.001607713 0.69190695
#    F |  1      0.034995041 0.24282561 0.003641355 0.28146201
#    T |  2      0.003164502 0.01360840 0.009858147 0.02663104
#         sum    0.700134115 0.28475867 0.015107215 1.00000000



#                                 Reference (validation)    V
#                        0           1            2         sum  
#    G |     0   0.661457499 0.028426264 0.001624666 0.69150843
#    F |     1   0.036996424 0.249635867 0.004604317 0.29123661
#    T |     2   0.001680192 0.006696538 0.008878233 0.01725496
#            sum 0.700134115 0.284758669 0.015107215 1.00000000


  

round((scenario_AA$matrix * 100), 1)

# The problem is predominantly that GFT maps areas as Planted/plantation that the reference classifies as Naturally regenerating forest.
# UA (planted) = 49.0 %;  Commission Error (Planted) = 51.0 %
# Total area mapped as Planted:  0.002410032 + 0.006858983 + 0.008908720 = 0.01817774 
                              # (GFT estimates 1.818% of the total area as Planted/plantation forest.)

# 0.241 percentage points = GFT Planted -> Reference Non-Forest
# 0.686 percentage points = GFT Planted -> Reference Natural
# 0.891 percentage points = GFT Planted -> Reference Planted

# 0.006858983 / 0.01817773 = 37.7 % of the area mapped as Planted is estimated to actually be Natural.
# 0.002410032 / 0.01817773 = 13.3 % of the area mapped as Planted is estimated to actually be Non-Forest.
# 47.0 + 10.3 = 57.3 % Commission Error (Planted)  (v1)
# 37.7 + 13.3 = 51.0 % Commission Error (Planted)  (v22)

# Omission Error
# (46.9%; v1) 41.0% of the reference Planted/plantation forest area is omitted by GFT.
# Reference Planted → GFT Natural: 30.4 %
# Reference Planted → GFT Non-Forest: 10.6 %



# Conclussion: 
# The major issue with GFT's Planted class is over-mapping Planted forest in areas that the reference classifies as Naturally 
# regenerating forest (commission error - planted: 51%).
# Similarly, GFT fails to map a substantial proportion of reference Planted forest as Planted (omission error - planted: 41%)


## Natural
# 0.036 percentage points = GFT Natural -> Reference Non-Forest
# 0.250 percentage points = GFT Natural -> Reference Natural
# 0.005 percentage points = GFT Natural -> Reference Planted

# 0.004590783 / 0.28991532 = 1.6 % of the area mapped as Natural is estimated to actually be Planted
# 0.035749511 / 0.28991532 = 12.3 % of the area mapped as Natural is estimated to actually be Non-Forest.
# 1.6 + 12.3 = (14.7; v1) 13.9 % Commission Error (Natural)





## Confidence intervals:   CI95 = 1.96 × SE
z <- 1.96

CI95_UA <- z * scenario_AA$SEua * 100; CI95_UA
#          0           1           2
#  0.3990156   1.0321469   4.6753586  (v1)
#  0.3906253   1.0092936   4.9854162  (v22)
#  0.3906253   1.0263235   3.8462713  /v23)
#  0.3910339 1.0184657 5.1382651  (v2)


CI95_PA <- z * scenario_AA$SEpa * 100; CI95_PA
#          0           1           2
#  0.4303009   0.9909252   5.3406960  (v1)
#  0.4233528   0.9649542   5.3462836  (v22)
#  0.4233528   1.0235378   5.3275926  (v23)
#  0.4265420 0.9635744 5.3447672  (v2)


## Commission error (%)
commission <- (1 - scenario_AA$UA) * 100
commission

## Omission error (%)
omission <- (1 - scenario_AA$PA) * 100
omission



### Errors: Reporting table ####
v <- "GFT_v1_Valid_c2"
v <- "GFT_v22_Valid_c2"
v <- "GFT_v23_Valid_c2"
v <- "GFT_v2_Valid_c2"
xlsx_fileName <- paste0("Table_ErrorMatrix_", v, ".xlsx")
png_file <- paste0("Err_matr_", v, ".png")

report_error_matrix <- function(data,
                                map_col,
                                ref_col,
                                assessment,
                                output_dir,
                                sheet_name = NULL,
                                excel_file = xlsx_fileName,
                                png_file = png_file,
                                export_file = "no") {
  
  ## Names

  dataset_name <- as.character(substitute(data))
  
  if (is.null(sheet_name)) {
    sheet_name <- paste0("Err_matr_", map_col, "_", dataset_name)
  }
  
  ## Raw confusion matrix

  raw <- addmargins(table(     
    Map = factor(data[[map_col]],
                 levels = c(0, 1, 2),
                 labels = c("Non-forest", "Natural Forest", "Planted Forest")),
    Reference = factor(data[[ref_col]],
                       levels = c(0, 1, 2),
                       labels = c("Non-forest", "Natural Forest", "Planted Forest"))
  ))
  
  
  ## Cell proportions (%)
  
  #prop <- round(100 * raw / sum(raw[1:2, 1:2]), 1)
  prop <- raw
  prop_1 <- round(assessment$matrix, 3) * 100
  
  prop['Non-forest', 'Non-forest'] <- prop_1["0", "0"]
  prop['Non-forest', 'Natural Forest'] <- prop_1["0", "1"]
  prop['Non-forest', 'Planted Forest'] <- prop_1["0", "2"]
  prop['Non-forest', 'Sum'] <- prop_1["0", "sum"]
  
  prop['Natural Forest', 'Non-forest'] <- prop_1["1", "0"]
  prop['Natural Forest', 'Natural Forest'] <- prop_1["1", "1"]
  prop['Natural Forest', 'Planted Forest'] <- prop_1["1", "2"]
  prop['Natural Forest', 'Sum'] <- prop_1["1", "sum"]
  
  prop['Planted Forest', 'Non-forest'] <- prop_1["2", "0"]
  prop['Planted Forest', 'Natural Forest'] <- prop_1["2", "1"]
  prop['Planted Forest', 'Planted Forest'] <- prop_1["2", "2"]
  prop['Planted Forest', 'Sum'] <- prop_1["2", "sum"]
  
  prop['Sum', 'Non-forest'] <- prop_1["sum", "0"]
  prop['Sum', 'Natural Forest'] <- prop_1["sum", "1"]
  prop['Sum', 'Planted Forest'] <- prop_1["sum", "2"]
  prop['Sum', 'Sum'] <- prop_1["sum", "sum"]
  
  

  ## Commission errors

  commission <- c(
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$UA["0"]) * 100,
            1.96 * assessment$SEua["0"] * 100),
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$UA["1"]) * 100,
            1.96 * assessment$SEua["1"] * 100),
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$UA["2"]) * 100,
            1.96 * assessment$SEua["2"] * 100),
    
    "",
    ""
    
  )
  
  ## Omission errors

  
  omission <- c(
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$PA["0"]) * 100,
            1.96 * assessment$SEpa["0"] * 100),
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$PA["1"]) * 100,
            1.96 * assessment$SEpa["1"] * 100),
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$PA["2"]) * 100,
            1.96 * assessment$SEpa["2"] * 100),
    
    "",
    paste0("OA Acc. (CI95) [%] = ",
    sprintf("%.1f (%.1f)",
            assessment$OA * 100,
            1.96 * assessment$SEoa * 100))
    
  )
  
  ## Reporting table

  report_table <- data.frame(
    
    Class = c(
      "Non-forest",
      "Natural Forest",
      "Planted Forest",
      "Total",
      "Omission (CI95) [%]"
    ),
    
    Raw_NonF    = c(raw[1,1], raw[2,1], raw[3,1], raw[4,1], ""),
    Raw_NatF    = c(raw[1,2], raw[2,2], raw[3,2], raw[4,2], ""),
    Raw_PlaF    = c(raw[1,3], raw[2,3], raw[3,3], raw[4,3], ""),
    Counts_Total   = c(raw[1,4], raw[2,4], raw[3,4], raw[4,4], ""),
    
    Prop_NonF   = c(prop[1,1], prop[2,1], prop[3,1], prop[4,1], omission[1]),
    Prop_NatF   = c(prop[1,2], prop[2,2], prop[3,2], prop[4,2], omission[2]),
    Prop_PlaF   = c(prop[1,3], prop[2,3], prop[3,3], prop[4,3], omission[3]),
    Prop_Total  = c(prop[1,4], prop[2,4], prop[3,4], prop[4,4], omission[4]),
    
    commission_ci95 = commission,
    check.names = FALSE
    
  )
  
  report_table[5, "commission_ci95"] <- omission[5]
  
  names(report_table)[10] <- "Commission (CI95) [%]"
  

  ## Excel

  excel_path <- file.path(output_dir, excel_file)
  
  if (file.exists(excel_path)) {
    
    wb <- openxlsx::loadWorkbook(excel_path)
    
    if (sheet_name %in% names(wb)) {
      removeWorksheet(wb, sheet_name)
    }
    
  } else {
    
    wb <- createWorkbook()
    
  }
  
  addWorksheet(wb, sheet_name)
  
  writeData(
    wb,
    sheet = sheet_name,
    x = report_table
  )
  
  if (export_file == "yes"){
    saveWorkbook(
      wb,
      excel_path,
      overwrite = TRUE
    )
  } else{
    print("excel table not exported to disk")
  }
  
  ## Flextable

  ft <- flextable(report_table)
  
  ft <- bg(ft, bg = "white", part = "all")
  
  grey <- "#808080"
  
  border <- fp_border(color = grey, width = 1)
  
  ft <- border_remove(ft)
  ft <- border_outer(ft, border)
  ft <- border_inner_h(ft, border)
  ft <- border_inner_v(ft, border)
  
  ft <- add_header_row(
    ft,
    values = c(
      "",
      "Raw counts (Reference)",
      "Proportions [%] (Reference)",
      ""
    ),
    colwidths = c(1, 4, 4, 1)
  )
  
  ft <- bold(ft, part = "header")
  ft <- align(ft, align = "center", part = "header")
  ft <- bold(ft, j = 1, bold = TRUE, part = "body")
  ft <- align(ft, j = 2:10, align = "center", part = "body")
  ft <- valign(ft, valign = "center", part = "all")
  ft <- autofit(ft)
  ft <- bold(ft, i = 5, j = 10, bold = TRUE, part = "body")
  

  ## PNG

  if (export_file == "yes"){

    save_as_image(
      ft,
      path = file.path(output_dir,
                       png_file)
    )
  } else {
    print("png image not exported to disk")
  }
  

  

  ## Return objects

  invisible(
    list(
      raw_table = raw,
      table = report_table,
      flextable = ft
    )
  )
  
}



## Run the function
Valid_c2 <- map_ref_values   # change the name to write correct file/tab names

res <- report_error_matrix(
  data       = Valid_c2,             # change the name
  map_col    = "GFT_type",             
  ref_col    = "forest_type",
  assessment = scenario_AA,
  output_dir = dir_GFTv2_assessment_c2,     # change the name
  #export_file = "yes",
  export_file = "no",
  png_file = png_file
)

res$raw_table
res$table
res$flextable  ## Table 4 of the 2025 report





### MAPS ####

### Correctly and missclassified sample units (Figure 13) ####

head(scenario) ; nrow(scenario)
head(map_ref_values) ; nrow(map_ref_values)
unique(map_ref_values$GFT_type)  # 0, 1, 2
unique(map_ref_values$forest_type)  # 0, 1, 2   # c("Non-forest", "Natural Forest", "Planted Forest")

## ¡¡ Attention !! Having 3 classes, not all samples can have a unique error assignation, they can represent two different 
## class-specific errors simultaneously: e.g. one sample can represent commission (planted) and omission (natural),
## and therefore, it will appear in the 2 maps, with a different error classification.
## This is because commission and omission errors are evaluated from the perspective of each individual class.


#map_ref_values <- map_ref_values %>%
#  mutate(
#    class = case_when(
#      GFT_type == 0 & forest_type == 0 ~ "Non forest",
#      GFT_type == 1 & forest_type == 1 ~ "Natural Forest",
#      GFT_type == 2 & forest_type == 2 ~ "Planted Forest",
#      
#      GFT_type == 1 & (forest_type == 0 | forest_type == 2 ) ~ "Commission error (Natural Forest)",
#      GFT_type == 2 & (forest_type == 0 | forest_type == 1 ) ~ "Commission error (Planted Forest)",
#      
#      (GFT_type == 0 | GFT_type == 2) & forest_type == 1 ~ "Omission error (Natural Forest)",
#      (GFT_type == 0 | GFT_type == 1) & forest_type == 2 ~ "Omission error (Planted Forest)"
#    )
#  )
#
#head(map_ref_values)
#unique(map_ref_values$class)
#table(map_ref_values$class, useNA = "always")
#
#sum(is.na(map_ref_values$pixel_center_x))  # 0
#sum(is.na(map_ref_values$pixel_center_y))  # 0

## Errors from the Planted class
map_ref_values_planted <- map_ref_values %>%
  mutate(
    class = case_when(
      GFT_type == 0 & forest_type == 0 ~ "Non forest",
      GFT_type == 1 & forest_type == 1 ~ "Natural Forest",
      GFT_type == 2 & forest_type == 2 ~ "Planted Forest",
      
      GFT_type == 2 & (forest_type == 0 | forest_type == 1 ) ~ "Commission error (Planted Forest)",
      
      (GFT_type == 0 | GFT_type == 1) & forest_type == 2 ~ "Omission error (Planted Forest)",
      
      TRUE ~ "Not relevant"
    )
  )

head(map_ref_values_planted)
#view(map_ref_values_planted)
unique(map_ref_values_planted$class)
table(map_ref_values_planted$class, useNA = "always")


## Errors from the Natural class
map_ref_values_natural <- map_ref_values %>%
  mutate(
    class = case_when(
      GFT_type == 0 & forest_type == 0 ~ "Non forest",
      GFT_type == 1 & forest_type == 1 ~ "Natural Forest",
      GFT_type == 2 & forest_type == 2 ~ "Planted Forest",
      
      GFT_type == 1 & (forest_type == 0 | forest_type == 2 ) ~ "Commission error (Natural Forest)",

      (GFT_type == 0 | GFT_type == 2) & forest_type == 1 ~ "Omission error (Natural Forest)",
      
      TRUE ~ "Not relevant"
    )
  )

table(map_ref_values_natural$class, useNA = "always")




pts_planted <- st_as_sf(
  map_ref_values_planted,
  coords = c("pixel_center_x","pixel_center_y"),
  crs = 4326)

pts_natural <- st_as_sf(
  map_ref_values_natural,
  coords = c("pixel_center_x","pixel_center_y"),
  crs = 4326)


pts_planted
table(pts_planted$class)


##___________

### Write errors in KMLs and GeoPackages ####
GFT_ref_errors_planted <- pts_planted %>% 
  rename(GFT_C2_Assessment = class)

GFT_ref_errors_natural <- pts_natural %>% 
  rename(GFT_C2_Assessment = class)

table(GFT_ref_errors_planted$GFT_C2_Assessment)


### all samples (can be filtered using 'GFT_C2_Assessment')
#write_this <- "yes"
#write_this <- "no"
#if(write_this == "yes"){
#  st_write(GFT_ref_errors, 
#           paste0(dir_GFTv2_assessment_c2, "GFT_v2_C2_Assessment.kml"),
#           delete_dsn = TRUE)
#  
#  st_write(GFT_ref_errors, 
#           paste0(dir_GFTv2_assessment_c2, "GFT_v2_C2_Assessment.gpkg"),  # a GeoPackage
#           layer = "GFT_ref_errors")
#}




## Commission error (Planted Forest)
GFT_C2_CommissErrorPlanted <- GFT_ref_errors_planted %>% 
  filter(GFT_C2_Assessment == "Commission error (Planted Forest)") #%>% print()

GFT_C2_CommissErrorPlanted

write_this <- "yes"
write_this <- "no"
if(write_this == "yes"){
  st_write(GFT_C2_CommissErrorPlanted, 
           paste0(dir_GFTv2_assessment_c2, "GFT_v2_C2_CommissErrorPlanted.kml"),
           delete_dsn = TRUE)
}


## All errors planted
table(GFT_ref_errors_planted$GFT_C2_Assessment)

GFT_C2_AllErrors_planted <- GFT_ref_errors_planted %>% 
  filter(str_starts(GFT_C2_Assessment, "^(Comm|Om)")) #%>% pull("GFT_C2_Assessment") %>% table()

table(GFT_C2_AllErrors_planted$GFT_C2_Assessment)

write_this <- "yes"
write_this <- "no"
if(write_this == "yes"){
  st_write(GFT_C2_AllErrors_planted, 
           paste0(dir_GFTv2_assessment_c2, "GFT_v2_C2_AllErrors_Planted.kml"),
           delete_dsn = TRUE)
}



## Commission error (Natural Forest)
GFT_C2_CommissErrorNatural <- GFT_ref_errors_natural %>% 
  filter(GFT_C2_Assessment == "Commission error (Natural Forest)") #%>% print()

GFT_C2_CommissErrorNatural

write_this <- "yes"
write_this <- "no"
if(write_this == "yes"){
  st_write(GFT_C2_CommissErrorNatural, 
           paste0(dir_GFTv2_assessment_c2, "GFT_v2_C2_CommissErrorNatural.kml"),
           delete_dsn = TRUE)
}


## All errors natural
table(GFT_ref_errors_natural$GFT_C2_Assessment)

GFT_C2_AllErrors_natural <- GFT_ref_errors_natural %>% 
  filter(str_starts(GFT_C2_Assessment, "^(Comm|Om)")) #%>% pull("GFT_C2_Assessment") %>% table()

table(GFT_C2_AllErrors_natural$GFT_C2_Assessment)

write_this <- "yes"
write_this <- "no"
if(write_this == "yes"){
  st_write(GFT_C2_AllErrors_natural, 
           paste0(dir_GFTv2_assessment_c2, "GFT_v2_C2_AllErrors_Natural.kml"),
           delete_dsn = TRUE)
}







##___________


### Check Commission Errors ####

#GFT_C2_AllErrors %>% head()
#GFT_C2_AllErrors %>% pull(GFT_C2_Assessment) %>% unique() %>% sort()
#
#GFT_C2_AllErrors %>% #head()
#  #filter(str_starts(as.character(strata), "5") & str_starts(as.character(GFT_C2_Assessment), "Commi")) %>%  #nrow()   # 349
#  filter(str_starts(as.character(strata), "5") & str_starts(as.character(GFT_C2_Assessment), "Commi")) %>%  #nrow()   # 349
#  head()
#  #pull(strata) %>% unique() %>% sort()
#  #pull(sample_id) %in% c(1955516, 1955432) %>% sum()
#
#
#GFT_C2_AllErrors %>% #head()
#  filter(str_starts(as.character(GFT_C2_Assessment), "Commi")) %>%  #nrow()    # 1095
#  pull("strata") %>%  table()
#
#
#GFT_C2_AllErrors %>% #head()
#  filter(str_starts(as.character(GFT_C2_Assessment), "Commi")) %>% 
#  left_join(valid_all %>% select(Region, X2024_1st_sample_id), by = c("sample_id" = "X2024_1st_sample_id")) %>%  #nrow() # 1095   ##head()
#  #pull("Region") %>%  is.na() %>%  sum()  # 0
#  #left_join(valid_all %>% select(Region, location_id), by = c("sample_id" = "location_id")) %>%  #nrow() # 1095   #head()
#  #pull("Region") %>%  is.na() %>%  sum()  # 780
#  pull("Region") %>%  table() %>%  #sum()
#  sort(decreasing = TRUE)
#
#  
#
##        Northern, Central and Eastern Europe                               Northern Asia                   Alaska, Canada, Greenland 
##                                         214                                         167                                         101 
##                        Mediterranean Europe                                Eastern Asia                       Eastern South America 
##                                          98                                          87                                          81 
## USA, Mexico, Central America, the Caribbean                                   Australia                             Southern Africa 
##                                          69                                          61                                          56 
##                             Northern Africa                    South and Southeast Asia                       Western South America 
##                                          42                                          40                                          40 
##             New Zealand and Pacific Islands                   Central Asia, Middle East 
##                                          29                                          10 
#
#
## V2
##        Northern, Central and Eastern Europe                               Northern Asia 
##                                         212                                         167 
##         Alaska, Canada, Greenland                        Mediterranean Europe 
##                                         103                                          96 
##            Eastern Asia                       Eastern South America 
##                                         86                                          82 
##USA, Mexico, Central America, the Caribbean                                   Australia 
##                                         67                                          61 
##     Southern Africa                             Northern Africa 
##                                         58                                          44 
##                South and Southeast Asia                       Western South America 
##                                         41                                          41 
##            New Zealand and Pacific Islands                   Central Asia, Middle East 
##                                         29                                          11 
# 
###___________




### Comparison C2 with IIASA and Google forest types maps  ########


Valid_c2_IIASA_Google <- read.csv(paste0(dir_GFTv2_assessment_c2, "Valid_c2_coords_IIASA_Google_ForestTypes.csv"))

head(Valid_c2_IIASA_Google)
nrow(Valid_c2_IIASA_Google)
names(Valid_c2_IIASA_Google)

sort(unique(Valid_c2_IIASA_Google$IIASA_GFM))    #  0 1 2 3 4 5 6 7 8
# 1) naturally regenerating with no signs of management
# 2) naturally regenerating with signs of management
# 3) replanted forest
# 4) plantation forest
# 5) rubber
# 6) oil palms
# 7) fruit trees
# 8) agroforestry
table(Valid_c2_IIASA_Google$IIASA_GFM)    
sum(is.na(Valid_c2_IIASA_Google$IIASA_GFM)) 


sort(unique(Valid_c2_IIASA_Google$Google_ForestType))    #   1 2 3 4 5
#  1=Primary, 2=Naturally Regenerating, 3=Planted, 4=Plantation, 5=Tree Crops & Agroforestry, 6=Other land
table(Valid_c2_IIASA_Google$Google_ForestType)  


sort(unique(Valid_c2_IIASA_Google$type_class))  


## IIASA

Valid_c2_IIASA_Google <- Valid_c2_IIASA_Google %>%
  mutate(
    IIASA_forestType = case_when(
      IIASA_GFM %in% c(1, 2) ~ "Naturally regenerating forest", 
      IIASA_GFM %in% c(3, 4) ~ "Planted or plantation forest",  
      IIASA_GFM %in% c(5, 6, 7, 8) ~ "Non-forest",                
      TRUE ~ NA_character_
    ),
    C2_forestType = case_when(
      type_class %in% c(
        "no trees or shrubs present",
        "other wooded land",
        "trees for agricultural use",
        "trees in urban areas",
        "trees inside forest",
        "trees outside forest"
      ) ~ "Non-forest",
      type_class == "Naturally regenerating forest" ~ 
        "Naturally regenerating forest",
      type_class == "Planted or plantation forest" ~ 
        "Planted or plantation forest",
      TRUE ~ NA_character_
    )
  ) # %>% head()


filter_NEurope <- "yes"
filter_NEurope <- "no"
if(filter_NEurope == "yes"){
  Valid_c2_IIASA_Google <- Valid_c2_IIASA_Google %>% 
    filter(Region == "Northern, Central and Eastern Europe") # 
  nrow(Valid_c2_IIASA_Google) # 605
  sum(Valid_c2_IIASA_Google$IIASA_GFM == 0)  # 25
}

nrow(Valid_c2_IIASA_Google) 


tab <- table(
    C2 = factor(
      Valid_c2_IIASA_Google$C2_forestType,
      levels = c("Naturally regenerating forest", "Planted or plantation forest", "Non-forest")),
    IIASA = factor(
      Valid_c2_IIASA_Google$IIASA_forestType,
      levels = c("Naturally regenerating forest", "Planted or plantation forest", "Non-forest")),
    #useNA = "ifany"
    useNA = "no"
  )

addmargins(tab)


tab_pct <- round(100 * tab / sum(tab), 1)
addmargins(tab_pct)


agreement <- round(100 * mean(Valid_c2_IIASA_Google$C2_forestType == Valid_c2_IIASA_Google$IIASA_forestType,  na.rm = TRUE), 1)


tab_pct <- cbind(addmargins(tab_pct), `Total Agreement (%)` = c(rep(NA, nrow(addmargins(tab_pct)) - 1), agreement))

tab_pct

#


## Google
Valid_c2_IIASA_Google <- read.csv(paste0(dir_GFTv2_assessment_c2, "Valid_c2_coords_IIASA_Google_ForestTypes.csv"))

names(Valid_c2_IIASA_Google)
sort(unique(Valid_c2_IIASA_Google$Google_ForestType))
table(Valid_c2_IIASA_Google$Google_ForestType)
#  1=Primary, 2=Naturally Regenerating, 3=Planted, 4=Plantation, 5=Tree Crops & Agroforestry, 6=Other land



Valid_c2_IIASA_Google <- Valid_c2_IIASA_Google %>%
  mutate(
    GoogleFTM = case_when(
      Google_ForestType %in% c(1, 2) ~ "Naturally regenerating forest",  
      Google_ForestType %in% c(3, 4) ~ "Planted or plantation forest",   
      Google_ForestType %in% c(5, 6) ~                    "Non-forest",                                         
      TRUE ~ NA_character_
    ),
    C2_forestType = case_when(
      type_class %in% c(
        "no trees or shrubs present",
        "other wooded land",
        "trees for agricultural use",
        "trees in urban areas",
        "trees inside forest",
        "trees outside forest"
      ) ~ "Non-forest",
      type_class == "Naturally regenerating forest" ~ 
        "Naturally regenerating forest",
      type_class == "Planted or plantation forest" ~ 
        "Planted or plantation forest",
      TRUE ~ NA_character_
    )
  ) # %>% head()


filter_NEurope <- "yes"
filter_NEurope <- "no"
if(filter_NEurope == "yes"){
  Valid_c2_IIASA_Google <- Valid_c2_IIASA_Google %>% 
    filter(Region == "Northern, Central and Eastern Europe") # 
  nrow(Valid_c2_IIASA_Google) # 605
  table(Valid_c2_IIASA_Google$Google_ForestType)
  sum(is.na(Valid_c2_IIASA_Google$Google_ForestType))  # 0
}

nrow(Valid_c2_IIASA_Google) 
table(Valid_c2_IIASA_Google$GoogleFTM) 


tab <- table(
    C2 = factor(
      Valid_c2_IIASA_Google$C2_forestType,
      levels = c("Naturally regenerating forest", "Planted or plantation forest", "Non-forest")),
    Google = factor(
      Valid_c2_IIASA_Google$GoogleFTM,
      levels = c("Naturally regenerating forest", "Planted or plantation forest", "Non-forest")),
    #useNA = "ifany"
    useNA = "no"
  )

addmargins(tab)


tab_pct <- round(100 * tab / sum(tab), 1)
addmargins(tab_pct)


agreement <- round(100 * mean(Valid_c2_IIASA_Google$C2_forestType == Valid_c2_IIASA_Google$GoogleFTM,  na.rm = TRUE), 1)


tab_pct <- cbind(addmargins(tab_pct), `Total Agreement (%)` = c(rep(NA, nrow(addmargins(tab_pct)) - 1), agreement))

tab_pct

# A map of disagreement
#Valid_c2_IIASA_Google <- read.csv(paste0(dir_GFTv2_assessment_c2, "Valid_c2_coords_IIASA_Google_ForestTypes.csv"))
names(Valid_c2_IIASA_Google)

Valid_c2_IIASA_Google <- Valid_c2_IIASA_Google %>%
  mutate(
    disagreement = case_when(
      is.na(C2_forestType) | is.na(GoogleFTM) ~ NA_character_,
      
      C2_forestType == GoogleFTM ~ "Agreement",
      
      C2_forestType == "Non-forest" &
        GoogleFTM != "Non-forest" ~
        "C2 Non-forest / Google Forest",
      
      C2_forestType != "Non-forest" &
        GoogleFTM == "Non-forest" ~
        "C2 Forest / Google Non-forest",
      
      C2_forestType == "Naturally regenerating forest" &
        GoogleFTM == "Planted or plantation forest" ~
        "C2 Natural / Google Planted",
      
      C2_forestType == "Planted or plantation forest" &
        GoogleFTM == "Naturally regenerating forest" ~
        "C2 Planted / Google Natural",
      
      TRUE ~ "Other forest type disagreement"
    )
  )


head(Valid_c2_IIASA_Google)
names(Valid_c2_IIASA_Google)
sort(unique(Valid_c2_IIASA_Google$disagreement))
table(Valid_c2_IIASA_Google$disagreement)


Valid_c2_IIASA_Google <- Valid_c2_IIASA_Google %>%
  mutate(
    longitude = as.numeric(str_extract(.geo, "(?<=\\[)-?[0-9.]+")),
    latitude  = as.numeric(str_extract(.geo, "(?<=,)-?[0-9.]+"))
  )

ggplot(
  Valid_c2_IIASA_Google %>%
    filter(!is.na(disagreement),
           disagreement != "Agreement")
) +
  geom_point(
    aes(x = longitude, y = latitude, color = disagreement),
    size = 2
  ) +
  coord_fixed() +
  theme_minimal() +
  labs(
    x = "Longitude",
    y = "Latitude",
    color = "Disagreement"
  )


##___________














## Figure 13: ErrorDistribution ####

#world <- ne_countries(scale = "medium", returnclass = "sf")
world <- ne_download(scale = "medium", type = "land", category = "physical", returnclass = "sf")

# map
figure_title <- "GFT2020_V22 / Valid_c2"
figure_name <- "GFT2020_V22_Valid_c2"

figure_title <- "GFT2020_V23 / Valid_c2"
figure_name <- "GFT2020_V23_Valid_c2"

figure_title <- "GFT2020_V2 / Valid_c2"
figure_name <- "GFT2020_V2_Valid_c2"



plot_error_map <- function(pts, world, figure_title = NULL) {
  
  # Classes actually present in pts
  classes <- unique(pts$class)
  classes <- classes[!is.na(classes)]
  
  # Colours
  class_colours <- c(
    "Natural Forest" = "#95B958",
    "Planted Forest" = "#6A3D9A",
    "Commission error (Natural Forest)" = "#FF7F00",
    "Commission error (Planted Forest)" = "#FDBF00",
    "Omission error (Natural Forest)" = "#1F78B4",
    "Omission error (Planted Forest)" = "#6E9F6D",
    "Commission error (Natural Forest) / Omission error (Planted Forest)" = "#C47F00",
    "Commission error (Planted Forest) / Omission error (Natural Forest)" = "#005A8D"
  )
  
  # Point sizes
  class_sizes <- c(
    "Natural Forest" = 0.60,
    "Planted Forest" = 0.60,
    "Commission error (Natural Forest)" = 0.7,
    "Commission error (Planted Forest)" = 0.7,
    "Omission error (Natural Forest)"   = 0.7,
    "Omission error (Planted Forest)"   = 0.7,
    "Commission error (Natural Forest) / Omission error (Planted Forest)" = 0.7,
    "Commission error (Planted Forest) / Omission error (Natural Forest)" = 0.7
  )
  
  # Legend point sizes
  legend_sizes <- c(
    "Natural Forest" = 2,
    "Planted Forest" = 2,
    "Commission error (Natural Forest)" = 2,#4,
    "Commission error (Planted Forest)" = 2,#4,
    "Omission error (Natural Forest)"   = 2,#4,
    "Omission error (Planted Forest)"   = 2,#4
    "Commission error (Natural Forest) / Omission error (Planted Forest)" = 2,
    "Commission error (Planted Forest) / Omission error (Natural Forest)" = 2
  )
  
  # Start plot
  p <- ggplot() +
    geom_sf(
      data = world,
      fill = "white",
      colour = "black",
      linewidth = 0.2
    )
  
  # Add one layer for each class present
  for (cl in classes) {
    
    p <- p +
      geom_sf(
        data = filter(pts, class == cl),
        aes(colour = class),
        size = class_sizes[cl],
        alpha = ifelse(cl %in% c("Natural Forest", "Planted Forest"),
                       0.25, 0.95),
        show.legend = TRUE
      )
  }
  
  # Keep only colours/classes that actually occur
  
  class_order <- c(
    "Natural Forest",
    "Planted Forest",
    "Commission error (Natural Forest)",
    "Commission error (Planted Forest)",
    "Omission error (Natural Forest)",
    "Omission error (Planted Forest)",
    "Commission error (Natural Forest) / Omission error (Planted Forest)",
    "Commission error (Planted Forest) / Omission error (Natural Forest)"
  )
  
  # Legend layout: 2 rows if combined error classes are present
  nrow_legend <- if (any(grepl(" / ", classes, fixed = TRUE))) 2 else 1
  
  p <- p +
    scale_colour_manual(
      values = class_colours[classes],
      breaks = class_order[class_order %in% classes]
    ) +
    
    guides(
      colour = guide_legend(
        nrow = nrow_legend,
        byrow = TRUE,
        override.aes = list(
          size = legend_sizes[class_order[class_order %in% classes]],
          alpha = 1
        )
      )
    ) +
    
    coord_sf(
      xlim = c(-180, 180),
      ylim = c(-60, 85),
      expand = FALSE
    ) +
    
    ggtitle(figure_title) +
    
    theme_void() +
    theme(
      plot.title = element_text(
        hjust = 0.90,
        face = "bold",
        size = 12,
        margin = margin(b = 10)
      ),
      plot.title.position = "plot",
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_blank(),
      legend.text = element_text(size = 11)
    )
  
  return(p)
}


## Planted forests

head(pts_planted)
unique(pts_planted$class)
# "Natural Forest"                    "Non forest"                        "Not relevant"                     
# "Omission error (Planted Forest)"   "Commission error (Planted Forest)" "Planted Forest" 

pts_planted_all <- pts_planted
pts_planted <- pts_planted %>% 
  #filter(class %in% c("Planted Forest", "Commission error (Planted Forest)", "Omission error (Planted Forest)")) # if you want to plot also "Planted Frest"
  filter(class %in% c("Commission error (Planted Forest)", "Omission error (Planted Forest)"))   # 426 points

p_planted_1 <- plot_error_map(pts = pts_planted, world = world, figure_title = figure_title)
p_planted_1

# save figure
Fig13_dir <- dir_GFTv2_assessment_c2
figure_name

Fig13_Filename <- paste0("Fig_ErrorDistribution_", "PlantedForest_",
                         figure_name, ".png")

plot_this <- "yes"
plot_this <- "no"
if(plot_this == "yes"){
  ggsave(filename = file.path(Fig13_dir, Fig13_Filename), 
         plot = p_planted_1, 
         width = 20, height = 12, units = "cm", dpi = 600, bg = "white")
}



## Natural Forests
pts_natural_all <- pts_natural 
pts_natural <- pts_natural %>% 
  #filter(class %in% c("Natural Forest", "Commission error (Natural Forest)", "Omission error (Natural Forest)"))
  filter(class %in% c("Commission error (Natural Forest)", "Omission error (Natural Forest)"))   # 1713 points

p_natural_1<- plot_error_map(pts = pts_natural, world = world, figure_title = figure_title)
p_natural_1



# save figure
Fig13_Filename <- paste0("Fig_ErrorDistribution_", "NaturalForest_",
                         figure_name, ".png")
Fig13_Filename

plot_this <- "yes"
plot_this <- "no"
if(plot_this == "yes"){
  ggsave(filename = file.path(Fig13_dir, Fig13_Filename), 
         plot = p_natural_1, 
         width = 20, height = 12, units = "cm", dpi = 600, bg = "white")
}



# ________________ Below not yet run for this v2 ________________________ #

## Change in error status Map ####

dir_GFTv1_assessment_c2 <- "/Users/xavi_rp/Documents/JRC_D1/AccuracyAssessment_GFT/GFTv1_assessment_c2/"
GFT_v1_C2 <- st_read(paste0(dir_GFTv1_assessment_c2, "GFT_C2_Assessment.gpkg"), layer = "GFT_ref_errors")
GFT_v1_C2 
unique(GFT_v1_C2$GFT_C2_Assessment)
table(GFT_v1_C2$GFT_C2_Assessment)


GFT_ref_errors
unique(GFT_ref_errors$GFT_C2_Assessment)



GFT_change_status <- GFT_ref_errors %>% 
  select(sample_id, GFT_C2_Assessment) %>% 
  rename(GFT_v22_C2_Assessment = GFT_C2_Assessment) %>% #head
  st_join(GFT_v1_C2 %>% select(sample_id, GFT_C2_Assessment)) %>% 
  rename(GFT_v1_C2_Assessment = GFT_C2_Assessment) %>% 
  rename(sample_id = sample_id.x) %>% 
  select(-sample_id.y) %>% 
  relocate(GFT_v1_C2_Assessment, .before = GFT_v22_C2_Assessment)

GFT_change_status

GFT_change_status %>% 
  #filter(GFT_v1_C2_Assessment == GFT_v22_C2_Assessment) %>% nrow  # 20794
  filter(GFT_v1_C2_Assessment != GFT_v22_C2_Assessment) %>% nrow  # 818



table(GFT_v1_C2$GFT_C2_Assessment)
# Commission error (Natural Forest)    Commission error (Planted Forest)    Natural Forest   Non forest 
#                               890                                  295              5208        14170 
#   Omission error (Natural Forest)      Omission error (Planted Forest)    Planted Forest 
#                               662                                   55               332 


GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Commission error (Natural Forest)" & GFT_v22_C2_Assessment == "Commission error (Natural Forest)") %>% nrow  # 683
  
GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Commission error (Natural Forest)" & GFT_v22_C2_Assessment != "Commission error (Natural Forest)") %>% #nrow  # 207
  pull(GFT_v22_C2_Assessment) %>% table    # improved: 151 + 46 = 197
                                           # not improved: 10 (+ 683)

# Commission error (Planted Forest)      Non forest    Omission error (Planted Forest)    Planted Forest 
#                                 9             151                                  1                46



GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Omission error (Natural Forest)" & GFT_v22_C2_Assessment == "Omission error (Natural Forest)") %>% nrow  # 533
  
GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Omission error (Natural Forest)" & GFT_v22_C2_Assessment != "Omission error (Natural Forest)") %>% #nrow  # 129
  pull(GFT_v22_C2_Assessment) %>% table
# Commission error (Planted Forest)         Natural Forest 
#                                 5                    124 




GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Commission error (Planted Forest)" & GFT_v22_C2_Assessment == "Commission error (Planted Forest)") %>% nrow  # 169

GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Commission error (Planted Forest)" & GFT_v22_C2_Assessment != "Commission error (Planted Forest)") %>% #nrow  # 126
  pull(GFT_v22_C2_Assessment) %>% table    # improved: 87 + 20 = 107
                                           # not improved: 19 (+ 169)

# Commission error (Natural Forest)    Natural Forest    Non forest    Omission error (Natural Forest) 
#                                15                87            20                                  4 



GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Omission error (Planted Forest)" & GFT_v22_C2_Assessment == "Omission error (Planted Forest)") %>% nrow  # 34

GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Omission error (Planted Forest)" & GFT_v22_C2_Assessment != "Omission error (Planted Forest)") %>% #nrow  # 21
  pull(GFT_v22_C2_Assessment) %>% table    # improved: 18
                                           # not improved: 3 (+ 169)

# Commission error (Natural Forest)    Planted Forest 
#                                 3                18 



GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Natural Forest" & GFT_v22_C2_Assessment == "Natural Forest") %>% nrow  # 5052

GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Natural Forest" & GFT_v22_C2_Assessment != "Natural Forest") %>% #nrow  # 156
  pull(GFT_v22_C2_Assessment) %>% table    # improved: No sense
                                           # not improved: 38 + 118 

# Commission error (Planted Forest)   Omission error (Natural Forest) 
#                                38                               118 


GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Planted Forest" & GFT_v22_C2_Assessment == "Planted Forest") %>% nrow  # 293

GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Planted Forest" & GFT_v22_C2_Assessment != "Planted Forest") %>% #nrow  # 39
  pull(GFT_v22_C2_Assessment) %>% table    # improved: No sense
                                           # not improved: 33 + 6 

# Commission error (Natural Forest)   Omission error (Planted Forest) 
#                                33                                 6 



GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Non forest" & GFT_v22_C2_Assessment == "Non forest") %>% nrow  # 14030

GFT_change_status %>% 
  filter(GFT_v1_C2_Assessment == "Non forest" & GFT_v22_C2_Assessment != "Non forest") %>% #nrow  # 140
  pull(GFT_v22_C2_Assessment) %>% table()    # improved: No sense
                                           # not improved: 117 + 23 

# Commission error (Natural Forest)    Commission error (Planted Forest) 
#                               117                                   23 
  
  
  

# All this in one single table

GFT_change_table <- GFT_change_status %>%
  #as.data.frame() %>% 
  count(
    GFT_v1_C2_Assessment,
    GFT_v22_C2_Assessment,
    name = "N"
  ) %>%
  mutate(
    change = case_when(
      
      # Correct → correct
      GFT_v1_C2_Assessment %in% c(
        "Natural Forest", "Planted Forest", "Non forest"
      ) &
        GFT_v22_C2_Assessment %in% c(
          "Natural Forest", "Planted Forest", "Non forest"
        ) ~ "No change",
      
      # Error → correct
      GFT_v1_C2_Assessment %in% c(
        "Omission error (Natural Forest)",
        "Commission error (Natural Forest)",
        "Omission error (Planted Forest)",
        "Commission error (Planted Forest)"
      ) &
        GFT_v22_C2_Assessment %in% c(
          "Natural Forest", "Planted Forest", "Non forest"
        ) ~ "Improved",
      
      # Correct → error
      GFT_v1_C2_Assessment %in% c(
        "Natural Forest", "Planted Forest", "Non forest"
      ) &
        GFT_v22_C2_Assessment %in% c(
          "Omission error (Natural Forest)",
          "Commission error (Natural Forest)",
          "Omission error (Planted Forest)",
          "Commission error (Planted Forest)"
        ) ~ "Worsened",
      
      # Error → same error
      GFT_v1_C2_Assessment == GFT_v22_C2_Assessment ~ "Error unchanged",
      
      # Error → different error
      TRUE ~ "Error changed"
    )
  )

GFT_change_table

write_this <- "no"
if(write_this == "yes"){
  write.csv(GFT_change_table, paste0(dir_GFTv2_assessment_c2, "GFT_v1_v22_ChangeErrorStatus.csv"), row.names = FALSE)
}


GFT_change_table %>% 
  as.data.frame() %>% select(-geometry) %>% 
  filter_out(change %in% c("Error unchanged", "No change"))

GFT_change_table %>% 
  as.data.frame() %>% select(-geometry) %>% 
  #filter_out(change %in% c("Error unchanged", "No change")) %>% 
  group_by(change) %>% 
  summarise(N = sum(N)) %>% 
  arrange(N)



# A map
world <- ne_download(scale = "medium", type = "land", category = "physical", returnclass = "sf")

ch_p <- ggplot() +
  geom_sf(data = world, fill = "white", colour = "black", linewidth = 0.2) +
  geom_sf(
  data = GFT_change_table %>% filter(change %in% c("Error changed", "Worsened", "Improved")),
  aes(color = change),
  size = 0.5,
  key_glyph = "point") +
  guides(color = guide_legend(override.aes = list(size = 3))) +
  theme_minimal() +
  labs(color = "Change")

ch_p


plot_this <- "yes"
if(plot_this == "yes"){
  ggsave(filename = paste0(dir_GFTv2_assessment_c2, "GFT_v1_v22_ChangeErrorStatus_Map.png"), 
         plot = ch_p, 
         width = 20, height = 12, units = "cm", dpi = 600, bg = "white")
}












## 2-class assessment ####

### filtering C2 samples ##

length(unique(Valid_c2_GFT2020_V2_full$strata))   # 149
table(Valid_c2_GFT2020_V2_full$strata, useNA = "always") %>% sum  # 21612
table(Valid_c2_GFT2020_V2_full$strata, useNA = "always") %>% sort  # when using the full C2 dataset, there is no stratum with 0 or 1 samples
table(Valid_c2_GFT2020_V2_full$strata, useNA = "always") %>% length  # 150 (149 + NA). when using the full C2 dataset, there is no stratum with 0 or 1 samples

## Selecting those samples that fall in GFC-v4 = Forest
dir_GFC_assessment_c2 <- "/Users/xavi_rp/Documents/JRC_D1/AccuracyAssessment_Second/2nd_Assessment/GFC2020_v4_Valid_c2"
Valid_c2_GFC2020 <- read.csv(paste0(dir_GFC_assessment_c2, "/Valid_c2_coords_GFC2020_V4.csv"))   # GFC v4
head(Valid_c2_GFC2020)
nrow(Valid_c2_GFC2020)  # 6715
names(Valid_c2_GFC2020)


Valid_c2_GFC2020 %>% pull("strata") %>% table(useNA = "always") %>% sort %>% #sum # 6715
  length  # 120 (+1 NA) strata that fall in GFC-v4 = Forest, and with 1 or more samples (notice that there are only samples with forests in C2  (6715))
          # When collecting the rest of samples (Non-Forest), the rest of strata (29) get samples
          # Implicitly, this means that there are already 29 strata with no forest samples and, therefore, that should not add forest areas to the estimations

strataGFC_withForest <- Valid_c2_GFC2020 %>% pull("strata") %>% unique() %>% sort
length(strataGFC_withForest) # 120 strata that have samples with forest

## Identify strata
strata_area <- read.csv(paste0(dir_assessment2024, "strata_size.csv"))
head(strata_area)
strata_all <- strata_area$Strata %>% sort
# strata names in /Users/xavi_rp/.mounty/xavi_rp/JRC_D1/AstridHandoverToClement/Validation/stratification_CGLOPS/stratification_name.xlsx

strata_all[!strata_all %in% strataGFC_withForest] #%>% length   # 29 strata that have no forest  
# 1004 Africa*desert  
# 1221 Africa*Urban rare
# 1222 
# 2029 North America*tundra
# 2030 North America*Snow and Ice
# 2225 
# 4004 Asia*Desert
# 4029 4104 4221 4222 4226 5221 
# 5222 Europe*Water rare
# 5225 5226 5227 6004 6030 6104 6221 6222 6226 6227 7222 7225 8004 8221 8226


## Samples that fall into C2 = Forest and GFT-v2 = Forest   --> These are the ones relevant for the GFT 2-class assessment
Valid_c2_GFT2020_V2_OnlyForest <- Valid_c2_GFT2020_V2_full %>% 
  left_join(Valid_c2_GFC2020 %>% select(location_id, Map) %>% rename(GFC2020 = Map),
            by = "location_id") %>% #nrow # 21612   #head()
  filter(forest_class == "Forest" & GFT_forest == "Forest" ) %>% nrow  # 6658 - 5957
  
head(Valid_c2_GFT2020_V2_OnlyForest)
nrow(Valid_c2_GFT2020_V2_OnlyForest)

#write.csv(Valid_c2_GFT2020_V2_OnlyForest, 
#          paste0(dir_GFTv2_assessment_c2, "Valid_c2_GFT2020_V2_OnlyForest.csv"), row.names = FALSE)
  
Valid_c2_GFT2020_V2_OnlyForest <- read.csv(paste0(dir_GFTv2_assessment_c2, "Valid_c2_GFT2020_V2_OnlyForest.csv"))

nrow(Valid_c2_GFT2020_V2_OnlyForest)   # 5957
head(Valid_c2_GFT2020_V2_OnlyForest)   


length(unique(Valid_c2_GFT2020_V2_OnlyForest$strata))  # 118 strata with forest samples
table(Valid_c2_GFT2020_V2_OnlyForest$strata, useNA = "always") %>% sort

strataGFC_GFT_withForest <- Valid_c2_GFT2020_V2_OnlyForest$strata %>% unique %>% sort

strataGFC_withForest %>% length # 120
strataGFC_withForest[!strataGFC_withForest %in% strataGFC_GFT_withForest]
# 2223 North America * wetland rare
# 6029 northern eurasia * tundra
# I found 31 strata that ended up with no samples when removing the 758 samples that fall out of forest in GFC-v4. 
# These are actually non forested strata such as Africa desert, North America*tundra or Europe*Water rare. So, we 
# can go ahead with the assessment



### Calculating forest areas per stratum ####

library(terra)

koppen_final_100m_NEW_water_continent_rare1_WGs <- rast(paste0("/Users/xavi_rp/.mounty/xavi_rp/JRC_D1/AstridHandoverToClement/Validation/stratification_CGLOPS/", "koppen_final_100m_NEW_water_continent+rare1_WGS.tif"))

koppen_final_100m_NEW_water_continent_rare1_WGS  # uploaded to GEE to calculate forest areas per stratum 



koppen_final_100m_NEW_water_continent_rare1_WGS_EqualEarth <- rast(paste0("/Users/xavi_rp/.mounty/xavi_rp/JRC_D1/AstridHandoverToClement/Validation/stratification_CGLOPS/", "koppen_final_100m_NEW_water_continent+rare1_WGS_EqualEarth.tif"))

koppen_final_100m_NEW_water_continent_rare1_WGS_EqualEarth  # Has several issues in the metadata that prevent them of being uploaded to GEE
 

##___________
# Done in GEE. Script:  'GFT_v1_v2_Assessment/StratumForestAreas_GFCv4'

##___________


dir_GFTv2_asssessment_c2_2class <- "/Users/xavi_rp/Documents/JRC_D1/AccuracyAssessment_GFT/GFTv2_asssessment_c2_2class/"

# Identify GEE CSV files
gee_files <- list.files(
  path = dir_GFTv2_asssessment_c2_2class,
  pattern = "^GFC2020_V4_Forest_Stratum_Band_.*\\.csv$",
  full.names = TRUE
)

# Read and combine
df_forest_strata <- gee_files %>%
  map_dfr(read_csv, show_col_types = FALSE) %>% 
  select(stratum, forest_ha)

head(df_forest_strata)
nrow(df_forest_strata)  # 659
n_distinct(df_forest_strata$stratum)  # 149
sum(df_forest_strata$forest_ha, na.rm = TRUE)   # 4158882326 ha
sum(df_forest_strata$forest_ha, na.rm = TRUE) / 10^6   # 4158.882 Mha

# Export consolidated CSV
write_csv(df_forest_strata, paste0(dir_GFTv2_asssessment_c2_2class, "GFC2020_V4_Forest_Stratum_All_Bands.csv"))




# Aggregate forest area by stratum
df_stratum_weights <- df_forest_strata %>%
  group_by(stratum) %>%
  summarise(area_ha = sum(forest_ha, na.rm = TRUE), .groups = "drop") %>%
  mutate(stratum_weight = area_ha / sum(area_ha)) %>% 
  rename(forest_area_ha = area_ha)

head(df_stratum_weights)
nrow(df_stratum_weights)  # 149


# Check weights
sum(df_stratum_weights$stratum_weight)  # 1
sum(df_stratum_weights$forest_area_ha)       # 4158882326 ha

# Export
write_csv(df_stratum_weights, paste0(dir_GFTv2_asssessment_c2_2class, "GFC2020_V4_Forest_Stratum_Weights.csv"))





### 2-class assessment: Natural Forest vs Planted Forest ####

Valid_c2_GFT2020_V2_OnlyForest <- read.csv(paste0(dir_GFTv2_assessment_c2, "Valid_c2_GFT2020_V2_OnlyForest.csv"))

head(Valid_c2_GFT2020_V2_OnlyForest)
nrow(Valid_c2_GFT2020_V2_OnlyForest)   # 5957

sort(unique(Valid_c2_GFT2020_V2_OnlyForest$GFT2020_V2))  # 1 10 20:   1: Naturally regenerating forest; 10: Primary forest; 20: Planted/plantation forest
sort(unique(Valid_c2_GFT2020_V2_OnlyForest$type_class))  # "Naturally regenerating forest"   "Planted or plantation forest" 


map_ref_values_2class <- Valid_c2_GFT2020_V2_OnlyForest %>%
  mutate(
    reference_2class = case_when(
      type_class == "Naturally regenerating forest" ~ 1,
      type_class == "Planted or plantation forest"  ~ 2
    ),
    map_2class = case_when(
      GFT2020_V2 %in% c(1, 10) ~ 1,
      GFT2020_V2 == 20         ~ 2
    )
  )


head(map_ref_values_2class)

table(map_ref_values_2class$reference_2class, useNA = "always")
table(map_ref_values_2class$map_2class, useNA = "always")

addmargins(
  table(
    Reference = map_ref_values_2class$reference_2class,
    GFT2020_V2 = map_ref_values_2class$map_2class
  )
)

colSums(is.na(map_ref_values_2class[, c("reference_2class", "map_2class")]))



# Load forest-specific stratum weights
df_stratum_weights <- read.csv(paste0(dir_GFTv2_asssessment_c2_2class, "GFC2020_V4_Forest_Stratum_Weights.csv"))
head(df_stratum_weights)

# Prepare Nh_strata for stehman2014()
Nh_strata <- df_stratum_weights$forest_area_ha
names(Nh_strata) <- df_stratum_weights$stratum

(Nh_strata) %>% sort
sum(Nh_strata)                 # 4,158,882,326 ha
length(Nh_strata)  # 149


# 30 strata with positive GFC2020 v4 forest area but no samples in our two-class assessment dataset.
# Forest area in strata without assessment samples
missing_strata <- setdiff(strata_with_area, strata_with_samples)

df_stratum_weights %>%
  filter(as.character(stratum) %in% missing_strata) %>%
  arrange(desc(forest_area_ha)) %>%
  select(stratum, forest_area_ha, stratum_weight)

# Total proportion of forest area without samples
sum(Nh_strata[missing_strata]) / sum(Nh_strata)  # The missing strata account for only 0.1649% of the total GFC2020 v4 forest area.
                                                 # 99.8351% of the forest area is represented by strata containing assessment samples.

sum(Nh_strata[missing_strata])  #    6858962    Forest area without samples (ha)
sum(Nh_strata)                  # 4158882326    Total forest area (ha)



strata_to_check <- c("2223", "6029")

## 1. GFC2020 v4: samples mapped as Forest in these strata
Valid_c2_GFC2020 %>%
  filter(as.character(strata) %in% strata_to_check) %>%
  count(strata, Map, forest_class, type_class)

## 2. Full C2 dataset: reference and GFT map classifications
Valid_c2_GFT2020_V2_full %>%
  filter(as.character(strata) %in% strata_to_check) %>%
  count(strata, forest_class, GFT_forest, GFT2020_V2, type_class) %>%
  arrange(strata, forest_class, GFT_forest)

## 3. Check whether the samples are in the assessment dataset
Valid_c2_GFT2020_V2_OnlyForest %>%
  filter(as.character(strata) %in% strata_to_check) %>%
  count(strata, type_class, GFT2020_V2)

## 4. Forest areas assigned to these strata
df_stratum_weights %>%
  filter(as.character(stratum) %in% strata_to_check) %>%
  select(stratum, forest_area_ha, stratum_weight)


## Strata with no validation samples were automatically excluded from the estimation (by stehman2014). 
## These strata represented approximately 0.16% of the total mapped forest area.



#### Stehman ####
head(map_ref_values_2class)

# Strata
s <- map_ref_values_2class$strata
sum(is.na(s))
head(s)
table(s)
table(s) %>% sort

# Reference classification (C2)
r <- map_ref_values_2class$reference_2class
head(r)
table(r)

# Map classification (GFT2020 v2)
m <- map_ref_values_2class$map_2class
head(m)
table(m)

# Class order: 1 = Natural/prmary forest; 2 = Planted/plantation forest
order <- c(1, 2)

scenario_AA_2class <- stehman2014(
  s,
  r,
  m,
  Nh_strata,
  margins = TRUE,
  order
)

scenario_AA_2class  # Warning message: The following strata include only one observation: 2221; 2222; 4224; 6223; 8222; 8223 



## Overall accuracy
scenario_AA_2class$OA   # 0.9586316

## User's accuracy (commission-related)
scenario_AA_2class$UA
#        1         2 
#0.9817688 0.5704557 


## Commission error
1 - scenario_AA_2class$UA
#         1          2 
#0.01823116 0.42954430 


## Producer's accuracy (omission-related)
scenario_AA_2class$PA
#        1         2 
#0.9745844 0.6509655 

## Omission error
1 - scenario_AA_2class$PA
#          1          2 
# 0.02541559 0.34903448 




## Accuracy table with 95% confidence intervals ####

accuracy_table <- data.frame(
  Class = c("Overall accuracy",
            "Naturally regenerating forest",
            "Planted or plantation forest"),
  
  UA = c(NA, scenario_AA_2class$UA),
  SE_UA = c(NA, scenario_AA_2class$SEua),
  
  PA = c(NA, scenario_AA_2class$PA),
  SE_PA = c(NA, scenario_AA_2class$SEpa)
) %>%
  mutate(
    OA = c(scenario_AA_2class$OA, NA, NA),
    SE_OA = c(scenario_AA_2class$SEoa, NA, NA)
  ) %>%
  mutate(
    OA_LCL = OA - 1.96 * SE_OA,
    OA_UCL = OA + 1.96 * SE_OA,
    
    UA_LCL = UA - 1.96 * SE_UA,
    UA_UCL = UA + 1.96 * SE_UA,
    
    PA_LCL = PA - 1.96 * SE_PA,
    PA_UCL = PA + 1.96 * SE_PA
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x * 100, 2)))

accuracy_table


## Reporting table – GFT2020 v2, two-class assessment



report_error_matrix <- function(data,
                                map_col,
                                ref_col,
                                assessment,
                                output_dir,
                                sheet_name = NULL,
                                excel_file = xlsx_fileName,
                                png_file = png_file,
                                export_file = "no") {
  
  ## Names
  
  dataset_name <- as.character(substitute(data))
  
  if (is.null(sheet_name)) {
    sheet_name <- paste0("Err_matr_", map_col, "_", dataset_name)
  }
  
  # Excel sheet names: maximum 31 characters
  sheet_name <- substr(sheet_name, 1, 31)
  
  
  ## Class labels
  
  class_labels <- c(
    "Naturally regenerating forest (incl. primary)",
    "Planted/plantation forest"
  )
  
  
  ## Raw confusion matrix
  
  raw <- addmargins(table(
    Map = factor(data[[map_col]],
                 levels = c(1, 2),
                 labels = class_labels),
    Reference = factor(data[[ref_col]],
                       levels = c(1, 2),
                       labels = class_labels)
  ))
  
  
  ## Cell proportions (%)
  
  prop <- raw
  prop_1 <- round(assessment$matrix, 3) * 100
  
  prop[class_labels[1], class_labels[1]] <- prop_1["1", "1"]
  prop[class_labels[1], class_labels[2]] <- prop_1["1", "2"]
  prop[class_labels[1], "Sum"]           <- prop_1["1", "sum"]
  
  prop[class_labels[2], class_labels[1]] <- prop_1["2", "1"]
  prop[class_labels[2], class_labels[2]] <- prop_1["2", "2"]
  prop[class_labels[2], "Sum"]           <- prop_1["2", "sum"]
  
  prop["Sum", class_labels[1]] <- prop_1["sum", "1"]
  prop["Sum", class_labels[2]] <- prop_1["sum", "2"]
  prop["Sum", "Sum"]            <- prop_1["sum", "sum"]
  
  
  ## Commission errors
  
  commission <- c(
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$UA["1"]) * 100,
            1.96 * assessment$SEua["1"] * 100),
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$UA["2"]) * 100,
            1.96 * assessment$SEua["2"] * 100),
    
    "",
    ""
    
  )
  
  
  ## Omission errors
  
  omission <- c(
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$PA["1"]) * 100,
            1.96 * assessment$SEpa["1"] * 100),
    
    sprintf("%.1f (%.1f)",
            (1 - assessment$PA["2"]) * 100,
            1.96 * assessment$SEpa["2"] * 100),
    
    "",
    paste0("OA Acc. (CI95) [%] = ",
           sprintf("%.1f (%.1f)",
                   assessment$OA * 100,
                   1.96 * assessment$SEoa * 100))
    
  )
  
  
  ## Reporting table
  
  report_table <- data.frame(
    
    Class = c(
      class_labels,
      "Total",
      "Omission (CI95) [%]"
    ),
    
    Raw_Natural = c(raw[1,1], raw[2,1], raw[3,1], ""),
    Raw_Planted = c(raw[1,2], raw[2,2], raw[3,2], ""),
    Raw_Total   = c(raw[1,3], raw[2,3], raw[3,3], ""),
    
    Prop_Natural = c(prop[1,1], prop[2,1], prop[3,1], omission[1]),
    Prop_Planted = c(prop[1,2], prop[2,2], prop[3,2], omission[2]),
    Prop_Total   = c(prop[1,3], prop[2,3], prop[3,3], ""),
    
    commission_ci95 = commission,
    check.names = FALSE
    
  )
  
  report_table[4, "commission_ci95"] <- omission[4]
  
  names(report_table)[8] <- "Commission (CI95) [%]"
  
  
  ## Excel
  
  if (export_file == "yes") {
    
    excel_path <- file.path(output_dir, excel_file)
    
    if (file.exists(excel_path)) {
      
      wb <- openxlsx::loadWorkbook(excel_path)
      
      if (sheet_name %in% names(wb)) {
        removeWorksheet(wb, sheet_name)
      }
      
    } else {
      
      wb <- createWorkbook()
      
    }
    
    addWorksheet(wb, sheet_name)
    
    writeData(
      wb,
      sheet = sheet_name,
      x = report_table
    )
    
    saveWorkbook(
      wb,
      excel_path,
      overwrite = TRUE
    )
    
  } else {
    
    print("Excel table not exported to disk")
    
  }
  
  
  ## Flextable
  
  ft <- flextable(report_table)
  
  ft <- bg(ft, bg = "white", part = "all")
  
  grey <- "#808080"
  
  border <- fp_border(color = grey, width = 1)
  
  ft <- border_remove(ft)
  ft <- border_outer(ft, border)
  ft <- border_inner_h(ft, border)
  ft <- border_inner_v(ft, border)
  
  ft <- add_header_row(
    ft,
    values = c(
      "",
      "Raw counts (Reference)",
      "Proportions [%] (Reference)",
      ""
    ),
    colwidths = c(1, 3, 3, 1)
  )
  
  ft <- bold(ft, part = "header")
  ft <- align(ft, align = "center", part = "header")
  ft <- bold(ft, j = 1, bold = TRUE, part = "body")
  ft <- align(ft, j = 2:8, align = "center", part = "body")
  ft <- valign(ft, valign = "center", part = "all")
  ft <- autofit(ft)
  ft <- bold(ft, i = 4, j = 8, bold = TRUE, part = "body")
  
  
  ## PNG
  
  if (export_file == "yes") {
    
    save_as_image(
      ft,
      path = file.path(output_dir, png_file)
    )
    
  } else {
    
    print("PNG image not exported to disk")
    
  }
  
  
  ## Return objects
  
  invisible(
    list(
      raw_table = raw,
      table = report_table,
      flextable = ft
    )
  )
  
}

GFTv2_Valid_c2_2class <- map_ref_values_2class


v <- "GFT_v2_Valid_c2_2class"
xlsx_fileName <- paste0("Table_ErrorMatrix_", v, ".xlsx")
png_file <- paste0("Err_matr_", v, ".png")


res_2class <- report_error_matrix(
  data       = GFTv2_Valid_c2_2class,
  map_col    = "map_2class",
  ref_col    = "reference_2class",
  assessment = scenario_AA_2class,
  output_dir = dir_GFTv2_asssessment_c2_2class,
  excel_file = xlsx_fileName,
  #export_file = "yes",
  export_file = "no",
  png_file = png_file
)


res_2class$raw_table
res_2class$table
res_2class$flextable


#




### Error maps ####

head(map_ref_values_2class)
unique(map_ref_values_2class$GFT2020_V2)  # 10  1 20
table(map_ref_values_2class$GFT2020_V2, useNA = "always")  # 2683 2740  534    0 
table(map_ref_values_2class$GFT2020_V2, useNA = "always") %>% sum  # 5957


head(map_ref_values_2class)
nrow(map_ref_values_2class)  # 5957
unique(map_ref_values_2class$reference_2class) 
unique(map_ref_values_2class$map_2class) 
table(map_ref_values_2class$reference_2class)
table(map_ref_values_2class$reference_2class) %>% sum  # 5957
unique(map_ref_values_2class$map_2class)
table(map_ref_values_2class$map_2class)
table(map_ref_values_2class$map_2class) %>% sum   # 5957

map_ref_values_2class_natural <- map_ref_values_2class %>%
  mutate(
    class = case_when(
      map_2class == 1 & reference_2class == 1 ~ "Natural Forest",
      map_2class == 2 & reference_2class == 2 ~ "Planted Forest",
      
      map_2class == 1 & reference_2class == 2 ~ "Commission error (Natural Forest)",
      
      map_2class == 2 & reference_2class == 1 ~ "Omission error (Natural Forest)",
      
      TRUE ~ "Not relevant"
    )
  )

head(map_ref_values_2class_natural)
table(map_ref_values_2class_natural$class, useNA = "always")


pts_natural_2class <- st_as_sf(
  map_ref_values_2class_natural,
  coords = c("X2024_1st_pixel_center_x","X2024_1st_pixel_center_y"),
  crs = 4326)

pts_natural_2class
table(pts_natural_2class$class)



map_ref_values_2class_planted <- map_ref_values_2class %>%
  mutate(
    class = case_when(
      map_2class == 1 & reference_2class == 1 ~ "Natural Forest",
      map_2class == 2 & reference_2class == 2 ~ "Planted Forest",
      
      map_2class == 2 & reference_2class == 1 ~ "Commission error (Planted Forest)",
      
      map_2class == 1 & reference_2class == 2 ~ "Omission error (Planted Forest)",
      
      TRUE ~ "Not relevant"
    )
  )

table(map_ref_values_2class_planted$class, useNA = "always")


pts_planted_2class <- st_as_sf(
  map_ref_values_2class_planted,
  coords = c("X2024_1st_pixel_center_x","X2024_1st_pixel_center_y"),
  crs = 4326)

table(pts_planted_2class$class)


## Planted forests
pts_planted_2class_all <- pts_planted_2class
pts_planted_2class <- pts_planted_2class_all %>% 
  #filter(class %in% c("Planted Forest", "Commission error (Planted Forest)", "Omission error (Planted Forest)")) # if you want to plot also "Planted Frest"
  filter(class %in% c("Commission error (Planted Forest)", "Omission error (Planted Forest)"))   # 340 points

p_planted_1 <- plot_error_map(pts = pts_planted_2class, world = world, figure_title = figure_title)
p_planted_1

# save figure
Fig13_dir <- dir_GFTv2_asssessment_c2_2class
figure_name

Fig13_Filename <- paste0("Fig_ErrorDistribution_", "PlantedForest_",
                         figure_name, "_2class.png")

plot_this <- "yes"
plot_this <- "no"
if(plot_this == "yes"){
  ggsave(filename = file.path(Fig13_dir, Fig13_Filename), 
         plot = p_planted_1, 
         width = 20, height = 12, units = "cm", dpi = 600, bg = "white")
}



## Natural Forests
pts_natural_2class_all <- pts_natural_2class
pts_natural_2class <- pts_natural_2class_all %>% 
  #filter(class %in% c("Natural Forest", "Commission error (Natural Forest)", "Omission error (Natural Forest)"))
  filter(class %in% c("Commission error (Natural Forest)", "Omission error (Natural Forest)"))   # 340 points

p_natural_1<- plot_error_map(pts = pts_natural_2class, world = world, figure_title = figure_title)
p_natural_1



# save figure
Fig13_Filename <- paste0("Fig_ErrorDistribution_", "NaturalForest_",
                         figure_name, "_2class.png")
Fig13_Filename

plot_this <- "yes"
plot_this <- "no"
if(plot_this == "yes"){
  ggsave(filename = file.path(Fig13_dir, Fig13_Filename), 
         plot = p_natural_1, 
         width = 20, height = 12, units = "cm", dpi = 600, bg = "white")
}



# one single figure


unique(pts_natural_2class_all$class)

pts_planted_natural_2class_all <- pts_planted_2class_all %>% 
  mutate(
    class = case_when(
      class == "Commission error (Planted Forest)" ~ "Commission error (Planted Forest) / Omission error (Natural Forest)",
      class == "Omission error (Planted Forest)" ~ "Commission error (Natural Forest) / Omission error (Planted Forest)",
      TRUE ~ "Not relevant"
    )
  ) %>% #pull(class) %>%  table
  filter_out(class == "Not relevant")


pts_planted_natural_2class_all



p_all_1<- plot_error_map(pts = pts_planted_natural_2class_all, world = world, figure_title = figure_title)
p_all_1


# save figure
Fig13_Filename <- paste0("Fig_ErrorDistribution_", "Natural_Planted_",
                         figure_name, "_2class.png")
Fig13_Filename

plot_this <- "yes"
plot_this <- "no"
if(plot_this == "yes"){
  ggsave(filename = file.path(Fig13_dir, Fig13_Filename), 
         plot = p_all_1, 
         width = 20, height = 12, units = "cm", dpi = 600, bg = "white")
}


