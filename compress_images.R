
library(magick)

# Compression settings
max_dimension <- 1600
jpeg_quality <- 80

# Find all JPEG photos, including in subfolders
image_files <- list.files(
  "images",
  pattern = "\\.(jpg|jpeg)$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

# File that keeps track of compressed images
log_file <- "compressed_images.csv"

# Load the compression history, if it exists
if (file.exists(log_file)) {
  compression_log <- read.csv(log_file)
} else {
  compression_log <- data.frame(
    file = character(),
    checksum = character()
  )
}

# Calculate total size before compression
size_before <- sum(file.size(image_files))

# Loop through every photo
for (file in image_files) {
  
  # Identify the current version of the file
  checksum <- unname(tools::md5sum(file))
  
  # Skip photos that have already been processed
  if (any(compression_log$file == file &
          compression_log$checksum == checksum)) {
    next
  }
  
  tryCatch({
    
    # Read, orient, and resize the photo
    img <- image_read(file) |>
      image_orient() |>
      image_resize(
        paste0(max_dimension, "x", max_dimension, ">")
      ) |>
      image_strip()
    
    # Create a temporary compressed file
    temp <- tempfile(fileext = ".jpg")
    
    image_write(
      img,
      path = temp,
      format = "jpeg",
      quality = jpeg_quality
    )
    
    # Only replace the photo if compression saves space
    if (file.size(temp) < file.size(file)) {
      
      if (!file.copy(temp, file, overwrite = TRUE)) {
        stop("Could not replace image")
      }
      
      message("Compressed: ", file)
      
    } else {
      message("Already optimized: ", file)
    }
    
    unlink(temp)
    
    # Record the processed version of the photo
    compression_log <- compression_log[
      compression_log$file != file, ]
    
    compression_log <- rbind(
      compression_log,
      data.frame(
        file = file,
        checksum = unname(tools::md5sum(file))
      )
    )
    
    # Save progress
    write.csv(
      compression_log,
      log_file,
      row.names = FALSE
    )
    
  }, error = function(e) {
    message("Error processing ", file, ": ", e$message)
  })
}

# Calculate total size after compression
size_after <- sum(file.size(image_files))

# Summarize results
cat(
  "\nJPEG compression complete!",
  "\nNumber of photos:", length(image_files),
  "\nOriginal size:", round(size_before / 1024^2, 2), "MB",
  "\nNew size:", round(size_after / 1024^2, 2), "MB",
  "\nSpace saved:", round((size_before - size_after) / 1024^2, 2), "MB",
  "\nPercent reduction:",
  round(100 * (1 - size_after / size_before), 1), "%\n"
)
