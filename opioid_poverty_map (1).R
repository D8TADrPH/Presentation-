# ============================================================
# ED Visits by Opioid Overdose + County Poverty Level Map
# County shading = % Children in Poverty (CHR 2025)
# ZIP shading = Opioid Overdose ED Visit Count
# ============================================================
# Install packages if needed (run once):
# install.packages(c("leaflet", "leaflet.extras", "sf", "dplyr",
#                    "readxl", "tigris", "htmlwidgets"))

library(leaflet)
library(leaflet.extras)
library(sf)
library(dplyr)
library(readxl)
library(tigris)
library(htmlwidgets)

options(tigris_use_cache = TRUE)

# ============================================================
# STEP 1: Load Opioid Overdose ED Visit Data
# ============================================================
oo_data <- read_excel("C:/Users/jlsmu/OneDrive/Desktop/Personal - Copy/ETSU/ILE/Maps/data.xlsx")
colnames(oo_data) <- c("County", "ZipCode", "DefinitionCount",
                        "TotalEDVisits", "PercentileLevel", "PctOfTotal")
oo_data <- oo_data %>%
  mutate(
    ZipCode         = as.character(ZipCode),
    DefinitionCount = as.numeric(DefinitionCount),
    TotalEDVisits   = as.numeric(TotalEDVisits)
  )

# ============================================================
# STEP 2: SUD / MAT Treatment Facilities (Combined)
# ============================================================
sud_mat_facilities <- data.frame(
  name    = c("Stepping Stone of NC (Boone)",
              "Stepping Stone of NC (N. Wilkesboro)",
              "ATS of North Carolina",
              "Watauga County Health Department (MAT)",
              "Ashe County Health Department (MAT)",
              "Alleghany County Health Department (MAT)",
              "Daymark Recovery Services - Watauga",
              "Smoky Mountain LME/MCO - Ashe",
              "New River Behavioral HealthCare"),
  address = c("643 Greenway Road, Boone, NC 28607",
              "527 West Park Circle, North Wilkesboro, NC 28659",
              "200 Northview Plaza, North Wilkesboro, NC 28659",
              "126 Poplar Grove Connector, Boone, NC 28607",
              "413 McConnell Street, Jefferson, NC 28640",
              "157 Health Services Road, Sparta, NC 28675",
              "281 Woodlawn Dr, Boone, NC 28607",
              "400 Government Circle, Jefferson, NC 28640",
              "325 Ashe Ave, West Jefferson, NC 28694"),
  phone   = c("828-265-7078", "336-568-0271", "336-818-0607",
              "828-264-3521", "336-246-9449", "336-372-5641",
              "828-264-3612", "336-246-2431", "336-246-2431"),
  type    = "SUD/MAT Treatment Facility",
  lat     = c(36.2168, 36.1765, 36.1798,
              36.2241, 36.4198, 36.5021,
              36.2100, 36.4200, 36.4026),
  lng     = c(-81.6746, -81.1496, -81.1521,
              -81.6812, -81.4732, -81.1198,
              -81.6680, -81.4650, -81.4904)
)

# ============================================================
# STEP 3: Criminal Justice Facilities
# ============================================================
cj_facilities <- data.frame(
  name    = c("Alleghany County Jail",
              "Ashe County Jail",
              "Watauga County Detention Center"),
  address = c("P.O. Box 53, Sparta, NC 28675",
              "140 Government Circle, Jefferson, NC 28640",
              "184 Hodges Gap Road, Boone, NC 28607"),
  phone   = c("336-372-4612", "336-246-3000", "828-265-3912"),
  type    = "Criminal Justice Facility",
  lat     = c(36.5057, 36.4219, 36.2198),
  lng     = c(-81.1173, -81.4701, -81.6412)
)

# ============================================================
# STEP 4: County Health Rankings 2025 — Poverty + Socioeconomic
# Note: No separate adult poverty rate available in CHR 2025.
# Median Household Income used as proxy alongside children in poverty.
# ============================================================
chr_data <- data.frame(
  County              = c("Alleghany", "Ashe", "Watauga"),
  Unemployment        = c(4.5, 3.0, 3.0),
  ChildrenInPoverty   = c(24.5, 22.0, 12.3),
  MedianHHIncome      = c(46571, 54589, 62045),
  Uninsured           = c(17.3, 13.6, 12.1),
  PoorFairHealth      = c(21.1, 17.8, 16.2),
  PCPRatio            = c("1,004:1", "2,055:1", "1,261:1"),
  MHRatio             = c("436:1", "564:1", "191:1")
)

# ============================================================
# STEP 5: Load ZIP and county boundaries
# ============================================================
nc_zips <- zctas(cb = TRUE, year = 2020) %>%
  st_transform(crs = 4326)

nc_zips_filtered <- nc_zips %>%
  filter(ZCTA5CE20 %in% oo_data$ZipCode)

nc_state <- counties(state = "NC", cb = TRUE, year = 2022) %>%
  st_transform(crs = 4326) %>%
  left_join(chr_data, by = c("NAME" = "County"))

# ============================================================
# STEP 6: Join OD data to ZIP boundaries
# ============================================================
oo_map_data <- nc_zips_filtered %>%
  left_join(oo_data, by = c("ZCTA5CE20" = "ZipCode"))

# ============================================================
# STEP 7: Color palettes
# County poverty = orange shading (light to dark)
# ZIP overdose   = red shading (light to dark)
# ============================================================
poverty_pal <- colorNumeric(
  palette  = "Oranges",
  domain   = c(0, 30),          # Poverty % range 0-30%
  na.color = "#eeeeee"
)

oo_pal <- colorNumeric(
  palette  = "YlOrRd",
  domain   = oo_map_data$DefinitionCount,
  na.color = "#D3D3D3"
)

# ============================================================
# STEP 8: County poverty tooltip labels
# ============================================================
poverty_labels <- lapply(1:nrow(nc_state), function(i) {
  if (is.na(nc_state$ChildrenInPoverty[i])) {
    return(htmltools::HTML(paste0("<strong>", nc_state$NAME[i], " County</strong>")))
  }
  htmltools::HTML(sprintf(
    "<strong>%s County — Poverty Indicators</strong>
     <hr style='margin:4px 0'/>
     <strong>Children in Poverty:</strong> %s%%<br/>
     <strong>Median Household Income:</strong> $%s<br/>
     <strong>Unemployment:</strong> %s%%<br/>
     <strong>Uninsured:</strong> %s%%<br/>
     <strong>Poor or Fair Health:</strong> %s%%<br/>
     <strong>Primary Care Ratio:</strong> %s<br/>
     <strong>Mental Health Ratio:</strong> %s<br/>
     <em style='font-size:11px;color:#888;'>
     Source: County Health Rankings 2025<br/>
     Note: Adult poverty rate not available in CHR 2025;<br/>
     Median HH Income shown as proxy.</em>",
    nc_state$NAME[i],
    nc_state$ChildrenInPoverty[i],
    formatC(nc_state$MedianHHIncome[i], format = "d", big.mark = ","),
    nc_state$Unemployment[i],
    nc_state$Uninsured[i],
    nc_state$PoorFairHealth[i],
    nc_state$PCPRatio[i],
    nc_state$MHRatio[i]
  ))
})

# ============================================================
# STEP 9: ZIP overdose tooltip labels
# ============================================================
oo_labels <- lapply(1:nrow(oo_map_data), function(i) {
  htmltools::HTML(sprintf(
    "<strong>ZIP: %s</strong><br/>
     <strong>County:</strong> %s<br/>
     <strong>Definition Count:</strong> %s<br/>
     <strong>Total ED Visits:</strong> %s<br/>
     <strong>Percentile Level:</strong> %s%%<br/>
     <strong>Pct of Total ED Visits:</strong> %s%%",
    oo_map_data$ZCTA5CE20[i],
    oo_map_data$County[i],
    oo_map_data$DefinitionCount[i],
    formatC(oo_map_data$TotalEDVisits[i], format = "d", big.mark = ","),
    round(oo_map_data$PercentileLevel[i] * 100, 0),
    round(oo_map_data$PctOfTotal[i] * 100, 0)
  ))
})

# ============================================================
# STEP 10: Facility icons
# ============================================================
sud_mat_icon <- makeAwesomeIcon(icon = "plus-square", library = "fa",
                                 markerColor = "green", iconColor = "white")
cj_icon      <- makeAwesomeIcon(icon = "institution", library = "fa",
                                 markerColor = "darkblue", iconColor = "white")

# ============================================================
# STEP 11: Build the map
# Layer order: poverty counties → ZIP overdose → county borders → markers
# ============================================================
oo_poverty_map <- leaflet(options = leafletOptions(zoomSnap = 0.5,
                                                    zoomDelta = 0.5)) %>%

  addProviderTiles(providers$CartoDB.Positron) %>%
  setView(lng = -81.3, lat = 36.3, zoom = 8) %>%

  # ---- LAYER 1: County poverty shading (bottom) ----
  addPolygons(
    data         = nc_state,
    fillColor    = ~poverty_pal(ChildrenInPoverty),
    fillOpacity  = 0.45,          # Semi-transparent so ZIP colors show through
    color        = "#333333",
    weight       = 2.5,
    opacity      = 0.9,
    label        = poverty_labels,
    labelOptions = labelOptions(
      style = list("font-weight" = "normal", padding = "5px 10px",
                   "background-color" = "white", "border" = "1px solid #ccc"),
      textsize = "13px", direction = "auto"),
    group        = "County Poverty Layer"
  ) %>%

  # ---- LAYER 2: ZIP overdose choropleth (on top of poverty) ----
  addPolygons(
    data         = oo_map_data,
    fillColor    = ~oo_pal(DefinitionCount),
    fillOpacity  = 0.75,
    color        = "#666666", weight = 1, opacity = 0.8,
    smoothFactor = 0.3,
    highlight    = highlightOptions(weight = 2.5, color = "#111111",
                                    fillOpacity = 0.95, bringToFront = TRUE),
    label        = oo_labels,
    labelOptions = labelOptions(
      style = list("font-weight" = "normal", padding = "5px 10px"),
      textsize = "14px", direction = "auto"),
    group        = "Overdose ED Visits"
  ) %>%

  # ---- LAYER 3: SUD/MAT markers ----
  addAwesomeMarkers(
    data  = sud_mat_facilities, lng = ~lng, lat = ~lat,
    icon  = sud_mat_icon, label = ~name,
    popup = ~paste0("<strong>", name, "</strong><br/>",
                    "Address: ", address, "<br/>",
                    "Phone: ", phone),
    group = "SUD/MAT Treatment Facilities"
  ) %>%

  # ---- LAYER 4: Criminal Justice markers ----
  addAwesomeMarkers(
    data  = cj_facilities, lng = ~lng, lat = ~lat,
    icon  = cj_icon, label = ~name,
    popup = ~paste0("<strong>", name, "</strong><br/>",
                    "Address: ", address, "<br/>",
                    "Phone: ", phone),
    group = "Criminal Justice Facilities"
  ) %>%

  # ---- Layer toggle ----
  addLayersControl(
    overlayGroups = c("County Poverty Layer",
                      "Overdose ED Visits",
                      "SUD/MAT Treatment Facilities",
                      "Criminal Justice Facilities"),
    options  = layersControlOptions(collapsed = FALSE),
    position = "bottomleft"
  ) %>%

  # ---- Poverty legend ----
  addLegend(
    pal      = poverty_pal,
    values   = nc_state$ChildrenInPoverty,
    title    = "% Children<br/>in Poverty",
    position = "topright",
    opacity  = 0.7,
    labFormat = labelFormat(suffix = "%", digits = 0)
  ) %>%

  # ---- Overdose legend ----
  addLegend(
    pal      = oo_pal,
    values   = oo_map_data$DefinitionCount,
    title    = "Overdose ED<br/>Definition Count",
    position = "topright",
    opacity  = 0.85,
    labFormat = labelFormat(digits = 0)
  ) %>%

  # ---- Scale bar ----
  addScaleBar(position = "bottomright",
              options = scaleBarOptions(imperial = TRUE)) %>%

  # ---- North arrow ----
  addControl(
    html = "<div style='background:white;padding:6px 10px;border-radius:4px;
            box-shadow:0 1px 4px rgba(0,0,0,0.3);font-size:22px;font-weight:bold;
            text-align:center;line-height:1.2;color:#333;'>
            &#8679;<br/><span style=\"font-size:11px;\">N</span></div>",
    position = "bottomright"
  ) %>%

  # ---- Title ----
  addControl(
    html = "<div style='background:white;padding:8px 14px;font-size:16px;
            font-weight:bold;border-radius:4px;
            box-shadow:0 1px 4px rgba(0,0,0,0.25);'>
            ED Visits by Opioid Overdose &amp; County Poverty Level</div>",
    position = "topleft"
  )

# ============================================================
# STEP 12: Display and save
# ============================================================
print(oo_poverty_map)

saveWidget(oo_poverty_map,
           "C:/Users/jlsmu/OneDrive/Desktop/Personal - Copy/ETSU/ILE/Maps/opioid_overdose_poverty_map.html",
           selfcontained = FALSE)

message("Map saved!")
