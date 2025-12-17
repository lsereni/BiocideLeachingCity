library(dplyr)
library(terra)
library(readxl)

# Load data
df_lf<- read_delim("Draft_LFPaper/2.csv", 
                             delim = ";", escape_double = FALSE, trim_ws = TRUE)
library(terra)
library(readxl)
library(dplyr)


df_lf <- read_excel("vegetation_litter_clean_20251103.xlsx")
koppent<- rast("koppen_geiger_0p00833333.tif")

df_lf$Latitude_N  <- as.numeric(df_lf$Latitude_N)
df_lf$Longitude_E <- as.numeric(df_lf$Longitude_E)


df_lf <- df_lf %>%
  mutate(
    Latitude_01  = round(Latitude_N, 2),
    Longitude_01 = round(Longitude_E, 2)
  )

#extract climate at high resolution 0.01 ####
na_idx <- which(is.na(df_lf$Climate))

if (length(na_idx) > 0) {
  
  
  
  points_vect <- vect(df_lf[na_idx, ],
                      geom = c("Longitude_01", "Latitude_01"),
                      crs = crs(koppent))
  
  valeurs_koppen <- terra::extract(koppent, points_vect)
  
  df_lf$Climate[na_idx] <- valeurs_koppen$koppen_geiger_0p00833333
}

na_idx <- which(is.na(df_lf$Climate))
# if cells not found extract climate at 0.5 degree resolution ####
if (length(na_idx) > 0) {
  # round lat and lon
  df_lf <- df_lf %>%
    mutate(
      Longitude_05 = ceiling(Longitude_E / 0.5) * 0.5 - 0.25,
      Latitude_05  = ceiling(Latitude_N  / 0.5) * 0.5 - 0.25
    )
  #create vectore of coordinate
  point05 <- vect(df_lf[na_idx, ],
                  geom = c("Longitude_05", "Latitude_05"),
                  crs = crs(koppent0p5))
  #load 0.5 degree Koppen map
  koppent0p5<-rast("koppen_geiger_0p5.tif")
  
  #extract koppen values from missing cells
  valeurs_koppen05 <- terra::extract(koppent0p5, point05)
  #fill missing Koppen Climate in df_lf
  df_lf$climate[na_idx] <- valeurs_koppen05$koppen_geiger_0p5
}


na_idx <- which(is.na(df_lf$climate))
#If still NA cells use 1degree map####
if (length(na_idx) > 0) {

  df_lf <- df_lf %>%
    mutate(
      Longitude_1 = round(Longitude_E) + 0.5,
      Latitude_1  = round(Latitude_N)  + 0.5
    )
  #Create vector of coordinates to extract
  point1 <- vect(df_lf[na_idx, ],
                 geom = c("Longitude_1", "Latitude_1"),
                 crs = crs(koppent1))
  #Load 1 degree map
  koppent1<-rast("koppen_geiger_1p0.tif")
  #Extract values
  valeurs_koppen1 <- terra::extract(koppent1, point1)
  #Fill empty values 
  df_lf$climate[na_idx] <- valeurs_koppen1$koppen_geiger_1p0
}

# convert numeric label to "true" classification code ####
#Store legend key
legend_koppen <- c(
  "Af","Am","Aw","BWh","BWk","BSh","BSk",
  "Csa","Csb","Csc","Cwa","Cwb","Cwc",
  "Cfa","Cfb","Cfc",
  "Dsa","Dsb","Dsc","Dsd",
  "Dwa","Dwb","Dwc","Dwd",
  "Dfa","Dfb","Dfc","Dfd",
  "ET","EF"
)

df_lf$Climate <- as.character(df_lf$Climate)
#Check cells with numeric Koppen code
num_idx <- grep("^[0-9]+$", df_lf$Climate)
#Convert to "true" classification code
df_lf$climate[num_idx] <- legend_koppen[as.numeric(df_lf$climate[num_idx])]
 
#Remove rounded lat and lon ####
df_lf <- df_lf %>%
  dplyr::select(-Latitude_01, -Longitude_01,
                -Latitude_05, -Longitude_05,
                -Latitude_1, -Longitude_1)

# Check if all rows are filled ####
if (any(is.na(df_lf$Climate))) {
  print("ERREUR : still NA in Climate column")
} else {
  print("OK : All Koppen climate are filled")
}

