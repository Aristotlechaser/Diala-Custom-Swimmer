# Custom Swimmer Plot for Patient Treatment Timeline
# Based on updated CSV with Length of Life data

# Read the updated data
data <- read.csv("Swimmer Plot Diala (Sheet1) (6).csv", stringsAsFactors = FALSE)

# Clean column names and data
colnames(data) <- trimws(colnames(data))
data[data == "n/a" | data == "NA" | data == "#VALUE!"] <- NA

# Remove empty rows
data <- data[!is.na(data$Patient.ID) & data$Patient.ID != "", ]

# Extract key information for each patient
patients <- data$Patient.ID
n_patients <- length(patients)

cat("Processing", n_patients, "patients\n")

# Create patient timeline data
patient_timelines <- list()

# Function to safely convert dates and calculate days from diagnosis
calculate_days_from_diagnosis <- function(target_date, diagnosis_date) {
  if (is.na(target_date) || target_date == "" || target_date == "n/a") {
    return(NA)
  }
  
  # Try to parse dates
  tryCatch({
    # Parse diagnosis date
    if (grepl("Dec-19", diagnosis_date)) {
      diag_parsed <- as.Date("2019-12-01")  # Approximate for Dec-19
    } else if (grepl("/", diagnosis_date)) {
      diag_parsed <- as.Date(diagnosis_date, format = "%m/%d/%Y")
    } else {
      diag_parsed <- as.Date(diagnosis_date)
    }
    
    # Parse target date
    if (grepl("/", target_date)) {
      target_parsed <- as.Date(target_date, format = "%m/%d/%Y")
    } else if (target_date == "2015") {
      target_parsed <- as.Date("2015-01-01")  # Approximate for year only
    } else {
      target_parsed <- as.Date(target_date)
    }
    
    # Calculate difference
    if (!is.na(diag_parsed) && !is.na(target_parsed)) {
      return(as.numeric(target_parsed - diag_parsed))
    }
    
    return(NA)
  }, error = function(e) {
    return(NA)
  })
}

# Create patient timeline data
patient_timelines <- list()

for (i in 1:n_patients) {
  patient_id <- patients[i]
  row <- data[i, ]
  
  # Calculate days from diagnosis to progression (if applicable) - handle multiple progressions
  progression_days_list <- c()
  
  # Check both DOP and DOP.2 columns for progression dates
  for (dop_col in c("DOP", "DOP.2")) {
    if (dop_col %in% colnames(data) && !is.na(row[[dop_col]]) && row[[dop_col]] != "" && row[[dop_col]] != "n/a") {
      # Handle multiple progression dates separated by commas
      progression_dates <- strsplit(as.character(row[[dop_col]]), ",")[[1]]
      for (prog_date in progression_dates) {
        prog_date <- trimws(prog_date)
        prog_days <- calculate_days_from_diagnosis(prog_date, row$DateofDiag)
        if (!is.na(prog_days) && prog_days > 0) {
          progression_days_list <- c(progression_days_list, prog_days)
        }
      }
    }
  }
  
  # Use the latest progression for timeline calculation
  progression_days <- if (length(progression_days_list) > 0) max(progression_days_list) else NA
  
  # Calculate days from diagnosis to death/last follow-up
  # If patient died, calculate days from diagnosis to death
  # If still alive, calculate days from diagnosis to progression or last known date
  
  total_days_from_diagnosis <- NA
  
  # First try to get the latest therapy date as minimum timeline
  max_therapy_day <- max(c(row$Days.ONC.STOP.DFD, row$RT.Stop.DFD, row$Re.RT.End.DFD, 
                          row$TDFD.Stop, row$TDFD.Stop.1, row$TDFD.Stop.2), na.rm = TRUE)
  if (!is.finite(max_therapy_day)) max_therapy_day <- 0
  
  # Calculate days from diagnosis to death if we have DOD
  death_days <- calculate_days_from_diagnosis(row$DOD, row$DateofDiag)
  
  # Determine total timeline and outcome
  if (!is.na(death_days) && death_days > 0) {
    total_days_from_diagnosis <- death_days
    outcome <- "Death"
  } else if (!is.na(progression_days) && progression_days > 0) {
    # If we have progression but no death, timeline goes a bit beyond progression
    total_days_from_diagnosis <- max(progression_days + 100, max_therapy_day + 50)
    outcome <- "Ongoing"  # Changed from "Progressive disease" to "Ongoing, still requires a marker
  } else {
    # For ongoing patients, use therapy data
    total_days_from_diagnosis <- max(max_therapy_day + 100, 365)  # At least 1 year
    outcome <- "Ongoing"
  }
  
  # Ensure we have a reasonable timeline
  if (is.na(total_days_from_diagnosis) || total_days_from_diagnosis <= 0) {
    total_days_from_diagnosis <- 730  # Default 2 years
  }
  
  # Initialize patient data
  patient_timelines[[patient_id]] <- list(
    total_days = total_days_from_diagnosis,
    outcome = outcome,
    therapies = list(),
    events = list()
  )
  
  # Extract therapy periods
  therapy_count <- 0
  
  # Radiation Therapy (RT) - fix column name access
  rt_start <- as.numeric(row$RT.Start.DFD)
  rt_stop <- as.numeric(row$RT.Stop.DFD)
  
  cat("DMG", patient_id, "RT Start:", rt_start, "RT Stop:", rt_stop, "\n")
  
  if (!is.na(rt_start) && !is.na(rt_stop) && rt_start >= 0 && rt_stop >= 0) {
    therapy_count <- therapy_count + 1
    patient_timelines[[patient_id]]$therapies[[therapy_count]] <- list(
      type = "Radiation Therapy",
      start = rt_start,
      end = rt_stop,
      name = "RT"
    )
    cat("Added RT therapy for", patient_id, "\n")
  }
  
  # Re-Radiation Therapy
  if (!is.na(row$Re.RT..Start.DFD) && !is.na(row$Re.RT.End.DFD) && 
      row$Re.RT..Start.DFD >= 0 && row$Re.RT.End.DFD >= 0) {
    therapy_count <- therapy_count + 1
    patient_timelines[[patient_id]]$therapies[[therapy_count]] <- list(
      type = "Re-Radiation Therapy",
      start = row$Re.RT..Start.DFD,
      end = row$Re.RT.End.DFD,
      name = "Re-RT"
    )
  }
  
  # ONC201 Treatment
  if (!is.na(row$Days.ONC.START.DFD) && !is.na(row$Days.ONC.STOP.DFD) && 
      row$Days.ONC.START.DFD >= 0 && row$Days.ONC.STOP.DFD >= 0) {
    therapy_count <- therapy_count + 1
    patient_timelines[[patient_id]]$therapies[[therapy_count]] <- list(
      type = "ONC201 Treatment",
      start = row$Days.ONC.START.DFD,
      end = row$Days.ONC.STOP.DFD,
      name = "ONC201"
    )
  }
  
  # Additional therapy types from therapy columns (now expanded to handle more columns)
  therapy_cols <- grep("Therapy.Types", colnames(row))
  start_cols <- grep("Therapy.Days.From.Diagnosis", colnames(row))
  stop_cols <- grep("TDFD.Stop", colnames(row))
  
  for (j in seq_along(therapy_cols)) {
    if (j <= length(start_cols) && j <= length(stop_cols)) {
      therapy_name <- row[[therapy_cols[j]]]
      start_day <- as.numeric(row[[start_cols[j]]])
      end_day <- as.numeric(row[[stop_cols[j]]])
      
      if (!is.na(therapy_name) && therapy_name != "" && 
          !is.na(start_day) && start_day >= 0) {
        
        # Set end day for single time point therapies (if missing or invalid)
        if (is.na(end_day) || end_day < start_day) {
          end_day <- start_day + 1  # Make it a 1-day period for visualization
        }
        
        # Regular therapy period (treat all therapies the same way)
        therapy_count <- therapy_count + 1
        patient_timelines[[patient_id]]$therapies[[therapy_count]] <- list(
          type = therapy_name,
          start = start_day,
          end = end_day,
          name = therapy_name
        )
      }
    }
  }
  
  # Add resection events if present
  if (!is.na(row$Resection) && row$Resection != "" && row$Resection != "N") {
    # Check for initial resection date
    if ("Resection.Date" %in% colnames(data) && !is.na(row$Resection.Date) && row$Resection.Date != "") {
      # Handle multiple resection dates separated by commas
      resection_dates_list <- strsplit(as.character(row$Resection.Date), ",")[[1]]
      for (resection_date in resection_dates_list) {
        resection_date <- trimws(resection_date)
        resection_day <- calculate_days_from_diagnosis(resection_date, row$DateofDiag)
        
        if (!is.na(resection_day) && resection_day >= 0) {
          if (length(patient_timelines[[patient_id]]$events) == 0) {
            patient_timelines[[patient_id]]$events <- list()
          }
          
          resection_event <- list(
            type = "Resection",
            day = resection_day,
            name = "Resection"
          )
          patient_timelines[[patient_id]]$events <- c(patient_timelines[[patient_id]]$events, list(resection_event))
        }
      }
    }
    
    # Check for re-resection date (second resection)
    if ("Re..Resection" %in% colnames(data) && !is.na(row$`Re..Resection`) && row$`Re..Resection` != "") {
      # Handle multiple re-resection dates separated by commas
      re_resection_dates_list <- strsplit(as.character(row$`Re..Resection`), ",")[[1]]
      for (re_resection_date in re_resection_dates_list) {
        re_resection_date <- trimws(re_resection_date)
        re_resection_day <- calculate_days_from_diagnosis(re_resection_date, row$DateofDiag)
        
        if (!is.na(re_resection_day) && re_resection_day >= 0) {
          if (length(patient_timelines[[patient_id]]$events) == 0) {
            patient_timelines[[patient_id]]$events <- list()
          }
          
          re_resection_event <- list(
            type = "Resection",
            day = re_resection_day,
            name = "Re-Resection"
          )
          patient_timelines[[patient_id]]$events <- c(patient_timelines[[patient_id]]$events, list(re_resection_event))
        }
      }
    }
  }
  
  # Add progression events if applicable (handle multiple progressions)
  if (length(progression_days_list) > 0) {
    # Add to existing events or create new list
    if (length(patient_timelines[[patient_id]]$events) == 0) {
      patient_timelines[[patient_id]]$events <- list()
    }
    
    # Add each progression event
    for (i in seq_along(progression_days_list)) {
      progression_event <- list(
        type = "Disease Progression",
        day = progression_days_list[i],
        name = paste("Progressive Disease", i)
      )
      patient_timelines[[patient_id]]$events <- c(patient_timelines[[patient_id]]$events, list(progression_event))
    }
  }
}

# Define color scheme for different therapy types
therapy_colors <- c(
  "Radiation Therapy" = "#87CEEB",        # Light blue
  "Re-Radiation Therapy" = "#4682B4",     # Steel blue  
  "ONC201 Treatment" = "#FFD700",         # Gold
  "Temozolomide" = "#FF6347",             # Tomato red
  "Everolimus" = "#98FB98",               # Pale green
  "Pabinostat" = "#DDA0DD",               # Plum
  "Temozolomide + Bevacizumab + Irinotecan" = "#DC143C", # Crimson
  "CAR-T" = "#8A2BE2",                    # Blue violet
  "Erlotinib" = "#FF69B4",                # Hot pink
  "Everolimus and Ribociclib" = "#00CED1", # Dark turquoise
  "Vincristine + Carboplatin" = "#DAA520",  # Goldenrod
  "Trametinib" = "#B22222",               # Fire brick
  "BXQ-350" = "#4169E1",                  # Royal blue
  "CCNU+Pabinostat" = "#9370DB"           # Medium purple
)

# Define symbols and colors for events/outcomes
event_symbols <- c(
  "Death" = 4,                            # X symbol
  "Ongoing" = 16,                         # Circle filled
  "Disease Progression" = 18,             # Diamond filled
  "Resection" = 18                        # Diamond filled (same as progression but different color)
)

event_colors <- c(
  "Death" = "#FF0000",                    # Red
  "Ongoing" = "#008000",                  # Green
  "Disease Progression" = "#FF4500",      # Orange red
  "Resection" = "#0000FF"                 # Blue
)

# Calculate plot dimensions
max_days <- max(sapply(patient_timelines, function(x) x$total_days), na.rm = TRUE)
max_days <- ceiling(max_days / 1000) * 1000  # Round up to nearest 1000

cat("Maximum timeline:", max_days, "days\n")

# Sort patients by timeline length (shortest to longest)
timeline_lengths <- sapply(patient_timelines, function(x) x$total_days)
patient_order <- order(timeline_lengths)
patients <- patients[patient_order]
patient_timelines <- patient_timelines[patient_order]

cat("Patients sorted by timeline length (shortest to longest)\n")

# Create the swimmer plot
png("custom_swimmer_plot.png", width = 1600, height = 1200, res = 150)

# Set up plot margins (reduced right margin since no legend)
par(mar = c(6, 8, 4, 2), xpd = TRUE)

# Create base plot
plot(1, type = "n", 
     xlim = c(0, max_days),
     ylim = c(0.5, n_patients + 0.5),
     xlab = "Days from Diagnosis", 
     ylab = "",
     axes = FALSE,
     main = "Patient Treatment Timeline from Diagnosis")

# Add x-axis
axis(1, at = seq(0, max_days, by = 1000), cex.axis = 0.9)

# Add y-axis with patient names
axis(2, at = 1:n_patients, labels = rev(patients), las = 2, tick = FALSE, cex.axis = 0.9)

# Draw patient timelines
for (i in 1:n_patients) {
  patient_id <- patients[i]
  y_pos <- n_patients - i + 1  # Reverse order
  patient_info <- patient_timelines[[patient_id]]
  
  # Draw background timeline (gray baseline) - extend to allow negative days
  rect(-10, y_pos - 0.4, patient_info$total_days, y_pos + 0.4, 
       col = "#E0E0E0", border = "#CCCCCC", lwd = 0.5)
  
  # Draw therapy periods (non-radiation first)
  for (therapy in patient_info$therapies) {
    # Skip radiation therapies for now - draw them last as overlays
    if (therapy$type %in% c("Radiation Therapy", "Re-Radiation Therapy")) {
      next
    }
    
    therapy_color <- therapy_colors[[therapy$type]]
    if (is.null(therapy_color)) {
      # Assign color based on therapy name keywords
      if (grepl("TMZ|Temozolomide", therapy$name, ignore.case = TRUE)) {
        therapy_color <- "#FF6347"  # Tomato
      } else if (grepl("Everolimus", therapy$name, ignore.case = TRUE)) {
        therapy_color <- "#98FB98"  # Pale green
      } else if (grepl("Pabinostat", therapy$name, ignore.case = TRUE)) {
        therapy_color <- "#DDA0DD"  # Plum
      } else if (grepl("CAR-T", therapy$name, ignore.case = TRUE)) {
        therapy_color <- "#8A2BE2"  # Blue violet
      } else if (grepl("Erlotinib", therapy$name, ignore.case = TRUE)) {
        therapy_color <- "#FF69B4"  # Hot pink
      } else if (grepl("Trametinib", therapy$name, ignore.case = TRUE)) {
        therapy_color <- "#B22222"  # Fire brick
      } else if (grepl("Vincristine|Carboplatin", therapy$name, ignore.case = TRUE)) {
        therapy_color <- "#DAA520"  # Goldenrod
      } else if (grepl("BXQ", therapy$name, ignore.case = TRUE)) {
        therapy_color <- "#4169E1"  # Royal blue
      } else if (grepl("CCNU", therapy$name, ignore.case = TRUE)) {
        therapy_color <- "#9370DB"  # Medium purple
      } else {
        therapy_color <- "#DDA0DD"  # Default plum
      }
    }
    
    rect(therapy$start, y_pos - 0.4, therapy$end, y_pos + 0.4, 
         col = therapy_color, border = "#333333", lwd = 1)
  }
  
  # Draw radiation therapies as semi-transparent overlays
  for (therapy in patient_info$therapies) {
    if (therapy$type == "Radiation Therapy") {
      # Black mesh with 50% opacity
      rect(therapy$start, y_pos - 0.4, therapy$end, y_pos + 0.4, 
           col = rgb(0, 0, 0, 0.5), border = "#000000", lwd = 2, density = 20, angle = 45)
      
      # Add RT label
      if (therapy$end - therapy$start > 50) {
        text((therapy$start + therapy$end) / 2, y_pos + 0.2, "RT", 
             cex = 0.7, col = "white", font = 2)
      }
    } else if (therapy$type == "Re-Radiation Therapy") {
      # Darker grey mesh with 50% opacity
      rect(therapy$start, y_pos - 0.4, therapy$end, y_pos + 0.4, 
           col = rgb(0.3, 0.3, 0.3, 0.5), border = "#333333", lwd = 2, density = 20, angle = -45)
      
      # Add Re-RT label
      if (therapy$end - therapy$start > 50) {
        text((therapy$start + therapy$end) / 2, y_pos + 0.2, "Re-RT", 
             cex = 0.7, col = "white", font = 2)
      }
    }
  }
  
  # Draw all events except resections and progressions first
  for (event in patient_info$events) {
    # Skip resections and progressions - draw them in specific order
    if (event$type == "Resection" || event$type == "Disease Progression") {
      next
    }
    
    # Regular event - use event symbols and colors
    event_symbol <- event_symbols[[event$type]]
    event_color <- event_colors[[event$type]]
    if (is.null(event_symbol)) event_symbol <- 15
    if (is.null(event_color)) event_color <- "purple"
    
    points(event$day, y_pos, pch = event_symbol, 
           col = event_color, bg = event_color, cex = 1.5)
  }
  
  # Draw resection markers as middle layer (blue diamonds)
  for (event in patient_info$events) {
    if (event$type == "Resection") {
      points(event$day, y_pos, pch = 18, 
             col = "#0000FF", bg = "#0000FF", cex = 3.0, lwd = 3)
    }
  }
  
  # Draw progression markers as topmost layer (orange diamonds) - above resections, smaller size
  for (event in patient_info$events) {
    if (event$type == "Disease Progression") {
      points(event$day, y_pos, pch = 18, 
             col = "#FF4500", bg = "#FF4500", cex = 2.0, lwd = 3)
    }
  }
  
  # Draw outcome marker at end of timeline
  outcome_symbol <- event_symbols[[patient_info$outcome]]
  outcome_color <- event_colors[[patient_info$outcome]]
  if (is.null(outcome_symbol)) outcome_symbol <- 16
  if (is.null(outcome_color)) outcome_color <- "black"
  
  # Make death markers (X symbols) bolder
  if (patient_info$outcome == "Death") {
    points(patient_info$total_days, y_pos, pch = outcome_symbol, 
           col = outcome_color, bg = outcome_color, cex = 2.5, lwd = 3)
  } else {
    points(patient_info$total_days, y_pos, pch = outcome_symbol, 
           col = outcome_color, bg = outcome_color, cex = 2)
  }
}

dev.off()

cat("Custom swimmer plot created: custom_swimmer_plot.png\n")
cat("Patients processed:", n_patients, "\n")
cat("Timeline range: 0 to", max_days, "days from diagnosis\n")
