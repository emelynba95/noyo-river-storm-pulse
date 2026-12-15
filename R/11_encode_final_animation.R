# ============================================================
# GEOG 576 - FINAL PROJECT
# Noyo River Watershed
# Script 11: Final Animation Encoding
# Emelyn Balbuena
# ============================================================

library(av)
library(gifski)
library(png)

# ------------------------------------------------------------
# 1. Project directories
# ------------------------------------------------------------

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (tolower(basename(project_dir)) == "final_project" ||
    !file.exists(file.path(project_dir, "index.qmd")) ||
    !dir.exists(file.path(project_dir, "data", "inputs"))) {
  stop("Run from the portable project root, not the original FINAL_PROJECT or R folder.")
}

output_dir <- file.path(project_dir, "outputs")
figure_dir <- file.path(project_dir, "figures")

frame_dir <- file.path(
  output_dir,
  "animation_frames"
)

# ------------------------------------------------------------
# 2. Animation settings
# ------------------------------------------------------------

fps <- 10

expected_frames <- 424L

frame_width <- 1920L
frame_height <- 1080L

preview_hour <- 165L

# ------------------------------------------------------------
# 3. Locate existing animation frames
# ------------------------------------------------------------

frame_files <- file.path(
  frame_dir,
  sprintf(
    "frame_%04d.png",
    seq_len(expected_frames)
  )
)

stopifnot(
  length(frame_files) == expected_frames,
  all(file.exists(frame_files)),
  all(file.info(frame_files)$size > 0)
)

cat("\nALL 424 FRAME FILES LOCATED\n")

# ------------------------------------------------------------
# 4. Corrected PNG integrity verification
# ------------------------------------------------------------

cat("\nVERIFYING FRAME INTEGRITY\n")

frame_integrity <- vapply(
  
  seq_along(frame_files),
  
  function(i) {
    
    path <- frame_files[i]
    
    result <- tryCatch(
      
      {
        
        img <- png::readPNG(
          path,
          native = TRUE
        )
        
        image_dimensions <- dim(img)
        
        length(image_dimensions) >= 2 &&
          all(
            image_dimensions[1:2] ==
              c(frame_height, frame_width)
          )
      },
      
      error = function(e) {
        
        cat(
          "\nERROR:",
          basename(path),
          conditionMessage(e),
          "\n"
        )
        
        FALSE
      },
      
      warning = function(w) {
        
        cat(
          "\nWARNING:",
          basename(path),
          conditionMessage(w),
          "\n"
        )
        
        FALSE
      }
    )
    
    if (i %% 50 == 0 || i == expected_frames) {
      
      cat(
        "Checked",
        i,
        "of",
        expected_frames,
        "frames\n"
      )
    }
    
    result
  },
  
  logical(1)
)

cat(
  "\nValid PNG frames:",
  sum(frame_integrity),
  "\n"
)

cat(
  "Invalid PNG frames:",
  sum(!frame_integrity),
  "\n"
)

if (!all(frame_integrity)) {
  
  print(frame_files[!frame_integrity])
  
  stop("Invalid animation frames detected.")
}

cat("\nFRAME INTEGRITY: PASSED\n")

# ------------------------------------------------------------
# 5. Define final output files
# ------------------------------------------------------------

mp4_file <- file.path(
  output_dir,
  "Noyo_Storm_Animation.mp4"
)

gif_file <- file.path(
  output_dir,
  "Noyo_Storm_Animation.gif"
)

static_file <- file.path(
  figure_dir,
  "Noyo_Storm_Animation_Static.png"
)

temp_mp4 <- file.path(
  output_dir,
  "Noyo_Storm_Animation_temp.mp4"
)

temp_gif <- file.path(
  output_dir,
  "Noyo_Storm_Animation_temp.gif"
)

# Remove temporary files from earlier attempts only.

unlink(c(temp_mp4, temp_gif))

# ------------------------------------------------------------
# 6. Encode high-resolution MP4
# ------------------------------------------------------------

cat("\nENCODING FINAL MP4\n")

av::av_encode_video(
  
  input = frame_files,
  
  output = temp_mp4,
  
  framerate = fps,
  
  codec = "libx264"
)

stopifnot(
  file.exists(temp_mp4),
  file.info(temp_mp4)$size > 0
)

# Verify video duration before replacing existing output.

expected_duration <- expected_frames / fps

video_info <- av::av_media_info(temp_mp4)

cat("\nENCODED VIDEO INFORMATION\n")

print(video_info)

stopifnot(
  abs(
    video_info$duration - expected_duration
  ) < 0.2
)

cat("\nMP4 ENCODING: PASSED\n")

# ------------------------------------------------------------
# 7. Encode looping GIF
# ------------------------------------------------------------

cat("\nENCODING FINAL GIF\n")

gifski::gifski(
  
  png_files = frame_files,
  
  gif_file = temp_gif,
  
  width = 1280,
  
  height = 720,
  
  delay = 1 / fps,
  
  loop = TRUE,
  
  progress = TRUE
)

stopifnot(
  file.exists(temp_gif),
  file.info(temp_gif)$size > 0
)

cat("\nGIF ENCODING: PASSED\n")

# ------------------------------------------------------------
# 8. Replace previous animation outputs
# ------------------------------------------------------------

mp4_replaced <- file.copy(
  
  temp_mp4,
  
  mp4_file,
  
  overwrite = TRUE
)

gif_replaced <- file.copy(
  
  temp_gif,
  
  gif_file,
  
  overwrite = TRUE
)

stopifnot(
  mp4_replaced,
  gif_replaced
)

# Confirm copied files match encoded file sizes.

stopifnot(
  
  file.info(mp4_file)$size ==
    file.info(temp_mp4)$size,
  
  file.info(gif_file)$size ==
    file.info(temp_gif)$size
)

unlink(c(temp_mp4, temp_gif))

cat("\nFINAL ANIMATION FILES REPLACED\n")

# ------------------------------------------------------------
# 9. Create corrected static fallback figure
# ------------------------------------------------------------

# Frame numbering begins at 1.
# Elapsed hour 165 corresponds to frame 166.

static_source <- file.path(
  
  frame_dir,
  
  sprintf(
    "frame_%04d.png",
    preview_hour + 1L
  )
)

stopifnot(file.exists(static_source))

static_copied <- file.copy(
  
  static_source,
  
  static_file,
  
  overwrite = TRUE
)

stopifnot(static_copied)

cat("\nSTATIC FALLBACK FIGURE: PASSED\n")

# ------------------------------------------------------------
# 10. Verify final output files
# ------------------------------------------------------------

final_files <- c(
  mp4_file,
  gif_file,
  static_file
)

stopifnot(
  
  all(file.exists(final_files)),
  
  all(file.info(final_files)$size > 0)
)

video_info <- av::av_media_info(mp4_file)

cat("\nFINAL VIDEO INFORMATION\n")

print(video_info)

stopifnot(
  
  abs(
    video_info$duration - expected_duration
  ) < 0.2
)

# ------------------------------------------------------------
# 11. Final output summary
# ------------------------------------------------------------

output_summary <- data.frame(
  
  product = c(
    "MP4 animation",
    "GIF animation",
    "Static fallback figure"
  ),
  
  filename = basename(final_files),
  
  size_mb = round(
    file.info(final_files)$size / 1024^2,
    2
  ),
  
  verified = TRUE
)

cat("\nFINAL OUTPUT SUMMARY\n")

print(
  output_summary,
  row.names = FALSE
)

write.csv(
  
  output_summary,
  
  file.path(
    output_dir,
    "Noyo_Final_Animation_Verification.csv"
  ),
  
  row.names = FALSE
)

# ------------------------------------------------------------
# 12. Completion statement
# ------------------------------------------------------------

cat("\n========================================\n")
cat("FINAL STORM ANIMATION COMPLETE\n")
cat("========================================\n")

cat(
  "\nTotal frames:",
  expected_frames,
  "\n"
)

cat(
  "\nFrames per second:",
  fps,
  "\n"
)

cat(
  "\nAnimation duration:",
  expected_duration,
  "seconds\n"
)

cat(
  "\nMP4 resolution:",
  frame_width,
  "x",
  frame_height,
  "\n"
)

cat("\nALL FINAL ANIMATION OUTPUTS VERIFIED\n")

cat("NO ANIMATION FRAMES WERE RERENDERED\n")

cat("========================================\n")