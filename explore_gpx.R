
# ============================================================
# CAMINO WEBSITE: GPS DATA PROCESSING
# ============================================================


# 1. LOAD PACKAGES AND PREPARE FOLDERS ------------------------

library(sf)

# Create processed data folder if it doesn't exist
dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. IMPORT GPX FILES -----------------------------------------

# Find all GPX files
gpx_files <- list.files(
  "data/gpx",
  pattern = "\\.gpx$",
  full.names = TRUE
)

# Check number of files
length(gpx_files)

# Read one GPX file
read_camino_gpx <- function(file) {
  
  track <- st_read(
    file,
    layer = "track_points",
    quiet = TRUE
  )
  
  track$activity <- basename(file)
  
  track
}

# Import all activities
camino_tracks <- lapply(gpx_files, read_camino_gpx)

# Combine all GPS points into one dataset
camino_all <- do.call(rbind, camino_tracks)

# Check combined data
nrow(camino_all)
length(unique(camino_all$activity))


# 3. SPLIT ACTIVITIES INTO WALKING SEGMENTS ------------------

# Separate GPS tracks at:
# - Track segment boundaries
# - Recording gaps longer than 30 minutes

split_walking_segments <- function(track) {
  
  # Put GPS points in recording order
  track <- track[
    order(
      track$track_seg_id,
      track$track_seg_point_id
    ),
  ]
  
  # Identify long recording gaps
  time_gaps <- diff(as.numeric(track$time))
  time_gaps[is.na(time_gaps)] <- 0
  
  # Identify changes in GPX track segment
  track_changes <- diff(track$track_seg_id)
  track_changes <- !is.na(track_changes) & track_changes != 0
  
  # Start a new segment at either type of break
  new_segment <- c(
    TRUE,
    time_gaps > 30 * 60 | track_changes
  )
  
  segment_id <- cumsum(new_segment)
  
  split(seq_len(nrow(track)), segment_id)
}


# 4. BUILD AND CLASSIFY CAMINO ROUTES ------------------------

route_rows <- list()

for (i in seq_along(camino_tracks)) {
  
  track <- camino_tracks[[i]]
  
  # Separate each activity into walking segments
  segments <- split_walking_segments(track)
  
  for (j in seq_along(segments)) {
    
    points <- segments[[j]]
    
    # Skip segments with fewer than two GPS points
    if (length(points) < 2) next
    
    # Classify the route
    # Activities 1-11: Camino del Norte
    # Activity 12, first segment: Camino del Norte
    # Activity 12, second segment onward: Camino Primitivo
    
    route_name <- if (i < 12 || (i == 12 && j == 1)) {
      "Camino del Norte"
    } else {
      "Camino Primitivo"
    }
    
    # Create a line from the GPS points
    route_line <- st_cast(
      st_combine(st_geometry(track[points, ])),
      "LINESTRING"
    )
    
    # Store route and activity information
    route_rows[[length(route_rows) + 1]] <- st_sf(
      activity = basename(gpx_files[i]),
      route = route_name,
      geometry = route_line
    )
  }
}

# Combine all classified route segments
camino_routes_sf <- do.call(rbind, route_rows)

# Ensure coordinates are longitude and latitude
camino_routes_sf <- st_transform(camino_routes_sf, 4326)

# Check route classifications
table(camino_routes_sf$route)

# Plot the classified routes
plot(
  camino_routes_sf["route"],
  main = "Camino del Norte and Camino Primitivo"
)


# 5. EXTRACT WALKING SEGMENT ENDPOINTS -----------------------

segment_endpoints <- do.call(
  rbind,
  lapply(seq_len(nrow(camino_routes_sf)), function(i) {
    
    line <- st_geometry(camino_routes_sf)[[i]]
    coords <- st_coordinates(line)
    
    data.frame(
      segment_id = i,
      activity = camino_routes_sf$activity[i],
      route = camino_routes_sf$route[i],
      
      start_lon = coords[1, "X"],
      start_lat = coords[1, "Y"],
      
      end_lon = coords[nrow(coords), "X"],
      end_lat = coords[nrow(coords), "Y"]
    )
  })
)

# View endpoint table
View(segment_endpoints)


# 6. CREATE OVERNIGHT STOPS TABLE ----------------------------

stops <- data.frame(
  
  stop_order = 1:29,
  
  stop = c(
    "Irun",
    "San Sebastián",
    "Zarautz",
    "Deba",
    "Markina-Xemein",
    "Mendata",
    "Pozueta",
    "Bilbao",
    "La Franca",
    "Pendueles",
    "Nueva",
    "Duesos",
    "Villaviciosa",
    "Oviedo",
    "Paladín",
    "Cornellana",
    "La Espina",
    "Tineo",
    "Colinas de Arriba",
    "Berducedo",
    "Castro",
    "A Fonsagrada",
    "O Cádavo",
    "Lugo",
    "San Romao",
    "Melide",
    "Ribadiso",
    "Santa Irene",
    "Santiago de Compostela"
  ),
  
  route = c(
    rep("Camino del Norte", 13),
    rep("Camino Primitivo", 16)
  ),
  
  notes = c(
    rep("", 8),
    "Bus transfer from Bilbao",
    rep("", 4),
    "Bus transfer from Villaviciosa",
    rep("", 15)
  ),
  
  stringsAsFactors = FALSE
)


# 7. MATCH GPS COORDINATES TO STOPS --------------------------

# Identify which GPS segment corresponds to each stop
endpoint_segment <- c(
  1, 1, 2, 3, 4, 5, 6, 7,
  8, 8, 9, 10, 11, 13, 13,
  14, 15, 16, 17, 18, 19, 20,
  21, 22, 23, 24, 27, 28, 29
)

# Identify whether to use the start or end of each segment
endpoint_type <- c(
  "start", "end", "end", "end", "end", "end", "end", "end",
  "start", "end", "end", "end", "end", "start", "end",
  "end", "end", "end", "end", "end", "end", "end",
  "end", "end", "end", "end", "end", "end", "end"
)

# Check that every stop has a coordinate assignment
stopifnot(
  length(endpoint_segment) == nrow(stops),
  length(endpoint_type) == nrow(stops),
  max(endpoint_segment) <= nrow(segment_endpoints)
)

# Create longitude and latitude columns
stops$longitude <- NA_real_
stops$latitude <- NA_real_

# Assign coordinates to each stop
for (i in seq_len(nrow(stops))) {
  
  segment <- endpoint_segment[i]
  
  if (endpoint_type[i] == "start") {
    
    stops$longitude[i] <- segment_endpoints$start_lon[segment]
    stops$latitude[i] <- segment_endpoints$start_lat[segment]
    
  } else {
    
    stops$longitude[i] <- segment_endpoints$end_lon[segment]
    stops$latitude[i] <- segment_endpoints$end_lat[segment]
    
  }
}

# View completed stops table
View(stops)


# 8. CALCULATE DAILY DISTANCES -------------------------------

daily_distances <- list()

for (i in seq_along(camino_tracks)) {
  
  track <- camino_tracks[[i]]
  
  segments <- split_walking_segments(track)
  
  # Calculate distance for each walking segment
  segment_distances <- sapply(segments, function(points) {
    
    if (length(points) < 2) return(0)
    
    line <- st_cast(
      st_combine(st_geometry(track[points, ])),
      "LINESTRING"
    )
    
    as.numeric(st_length(line))
  })
  
  # Store daily results
  daily_distances[[i]] <- data.frame(
    activity = basename(gpx_files[i]),
    route_segments = sum(lengths(segments) >= 2),
    distance_km = sum(segment_distances) / 1000
  )
}

# Combine daily distance results
distance_summary <- do.call(rbind, daily_distances)

# View distance table
View(distance_summary)


# 9. SAVE PROCESSED DATA -------------------------------------

# Save classified walking routes
st_write(
  camino_routes_sf,
  "data/processed/camino_routes.gpkg",
  delete_dsn = TRUE,
  quiet = TRUE
)

# Save daily distance summary
write.csv(
  distance_summary,
  "data/processed/distance_summary.csv",
  row.names = FALSE
)

# Save stops with GPS coordinates
write.csv(
  stops,
  "data/processed/stops.csv",
  row.names = FALSE
)

# Confirm saved route classifications
saved_routes <- st_read(
  "data/processed/camino_routes.gpkg",
  quiet = TRUE
)

table(saved_routes$route)

# Confirm saved stops
names(read.csv("data/processed/stops.csv"))

# ============================================================
# END OF SCRIPT
# ============================================================
