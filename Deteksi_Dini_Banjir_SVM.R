############################################################
# DETEKSI DINI BANJIR KABUPATEN SIKKA
# SVM + ARIMA + GEMPA + PETA
############################################################

# ==========================================================
# 1. LIBRARY
# ==========================================================
packages <- c("tidyverse","lubridate","caret",
              "forecast","readxl","e1071",
              "sf","leaflet")

for(pkg in packages){
  if(!require(pkg, character.only=TRUE)){
    install.packages(pkg)
    library(pkg, character.only=TRUE)
  }
}

# ==========================================================
# 2. DATA CUACA
# ==========================================================
data_sikka <- read_excel("D:/Data Sikka.xlsx")

data_sikka <- data_sikka %>%
  mutate(TANGGAL = dmy(TANGGAL)) %>%
  rename(
    Curah_hujan = `Curah hujan`,
    RH_avg      = `Kelembapan rata-rata`,
    Angin_avg   = `Kecepatan angin rata-rata`
  )

data_sikka$Curah_hujan <- as.numeric(gsub(",",".",data_sikka$Curah_hujan))
data_sikka$RH_avg      <- as.numeric(gsub(",",".",data_sikka$RH_avg))
data_sikka$Angin_avg   <- as.numeric(gsub(",",".",data_sikka$Angin_avg))

# ==========================================================
# 3. DATA GEMPA (RADIUS DIPERLUAS)
# ==========================================================
data_gempa <- read_excel("D:/Data Gempa 2023.xlsx")

data_gempa <- data_gempa %>%
  rename(
    tanggal = `DATE (GMT)`,
    lintang = `LINTANG (°)`,
    bujur   = `BUJUR (°)`,
    magnitudo = `MAGNITUDO (M)`
  ) %>%
  mutate(
    tanggal = as.Date(tanggal),
    magnitudo = as.numeric(magnitudo)
  )

gempa_sikka <- data_gempa %>%
  filter(
    lintang >= -9.5 & lintang <= -7.8,
    bujur   >= 121.5 & bujur <= 123.0
  )

# Rekap harian
gempa_harian <- gempa_sikka %>%
  group_by(tanggal) %>%
  summarise(
    jumlah_gempa = n(),
    rata_magnitudo = mean(magnitudo,na.rm=TRUE)
  )

# ==========================================================
# 4. GABUNG DATA
# ==========================================================
data_model <- data_sikka %>%
  left_join(gempa_harian, by=c("TANGGAL"="tanggal")) %>%
  mutate(
    jumlah_gempa = replace_na(jumlah_gempa,0),
    rata_magnitudo = replace_na(rata_magnitudo,0),
    status = factor(ifelse(Curah_hujan>50,"Waspada","Aman"))
  )

data_model <- na.omit(data_model)

# ==========================================================
# 5. SVM
# ==========================================================
set.seed(123)

idx <- createDataPartition(data_model$status,
                           p=0.7,list=FALSE)

trainData <- data_model[idx,]
testData  <- data_model[-idx,]

control <- trainControl(method="cv",number=10)

svm_model <- train(
  status ~ Curah_hujan + RH_avg +
    Angin_avg + jumlah_gempa + rata_magnitudo,
  data=trainData,
  method="svmRadial",
  preProcess=c("center","scale"),
  trControl=control
)

testData$Prediksi <- predict(svm_model,testData)

# ==========================================================
# 6. FORECAST ARIMA
# ==========================================================
ts_hujan <- ts(data_model$Curah_hujan,frequency=365)

fit_arima <- auto.arima(ts_hujan)
fc <- forecast(fit_arima,h=7)

prediksi_7hari <- data.frame(
  TANGGAL = seq(max(data_model$TANGGAL)+1,
                by="day",length.out=7),
  Curah_hujan = as.numeric(fc$mean),
  status = ifelse(fc$mean>50,"Waspada","Aman"),
  Longitude = 122.23,
  Latitude  = -8.67
)

# ==========================================================
# 7. BUAT SPATIAL DATA
# ==========================================================

## Titik prediksi ARIMA
prediksi_sf <- st_as_sf(
  prediksi_7hari,
  coords=c("Longitude","Latitude"),
  crs=4326
)

## Buffer zona waspada (radius 5 km)
zona_banjir <- prediksi_sf %>%
  filter(status=="Waspada") %>%
  st_transform(32751) %>%
  st_buffer(dist=5000) %>%
  st_transform(4326)

## Titik gempa
gempa_sf <- st_as_sf(
  gempa_sikka,
  coords=c("bujur","lintang"),
  crs=4326
)

# ==========================================================
# 8. PETA INTERAKTIF
# ==========================================================

leaflet() %>%
  addProviderTiles(providers$Esri.WorldImagery) %>%
  
  # Zona Banjir
  addPolygons(
    data=zona_banjir,
    fillColor="red",
    fillOpacity=0.4,
    color="darkred",
    weight=1,
    group="Zona Waspada Banjir"
  ) %>%
  
  # Titik Prediksi
  addCircleMarkers(
    data=prediksi_sf,
    radius=7,
    color=~ifelse(status=="Waspada","red","blue"),
    fillOpacity=0.9,
    popup=~paste(
      "<b>Tanggal:</b>",TANGGAL,"<br>",
      "<b>Curah Hujan:</b>",round(Curah_hujan,2),"mm<br>",
      "<b>Status:</b>",status
    ),
    group="Prediksi 7 Hari"
  ) %>%
  
  # Titik Gempa
  addCircleMarkers(
    data=gempa_sf,
    radius=~magnitudo*1.5,
    fillColor="yellow",
    fillOpacity=0.7,
    color="white",
    weight=0.5,
    popup=~paste(
      "<b>Tanggal:</b>",tanggal,"<br>",
      "<b>Magnitudo:</b>",magnitudo
    ),
    group="Gempa Sekitar Sikka"
  ) %>%
  
  setView(lng=122.23,lat=-8.67,zoom=9) %>%
  
  addLayersControl(
    overlayGroups=c("Zona Waspada Banjir",
                    "Prediksi 7 Hari",
                    "Gempa Sekitar Sikka"),
    options=layersControlOptions(collapsed=FALSE)
  )
