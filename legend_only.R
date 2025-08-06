# Legend Only - for Swimmer Plot
# Creates a separate legend file showing therapy types and key markers

# Define color scheme for different therapy types
therapy_colors <- c(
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
  "Resection" = 18                        # Diamond filled
)

event_colors <- c(
  "Death" = "#FF0000",                    # Red
  "Ongoing" = "#008000",                  # Green
  "Disease Progression" = "#FF4500",      # Orange red
  "Resection" = "#0000FF"                 # Blue
)

# Create the legend plot
png("swimmer_plot_legend.png", width = 800, height = 1000, res = 150)

# Set up plot margins
par(mar = c(2, 2, 3, 2), xpd = TRUE)

# Create empty plot
plot(1, type = "n", xlim = c(0, 10), ylim = c(0, 15), 
     axes = FALSE, xlab = "", ylab = "", 
     main = "Swimmer Plot Legend", cex.main = 1.5, font.main = 2)

# Therapy Types Legend
y_start <- 14
text(5, y_start, "THERAPY TYPES", cex = 1.3, font = 2, adj = 0.5)

therapy_names <- names(therapy_colors)
for (i in seq_along(therapy_names)) {
  y_pos <- y_start - 0.7 - (i * 0.4)
  
  # Draw colored rectangle
  rect(1, y_pos - 0.15, 2, y_pos + 0.15, 
       col = therapy_colors[i], border = "#333333", lwd = 1)
  
  # Add therapy name
  text(2.5, y_pos, therapy_names[i], cex = 0.8, adj = 0)
}

# Key Markers Section
key_y_start <- y_start - 0.7 - (length(therapy_names) * 0.4) - 1
text(5, key_y_start, "KEY MARKERS", cex = 1.3, font = 2, adj = 0.5)

# Disease Progression (Orange Diamond)
y_pos <- key_y_start - 0.7
points(1.5, y_pos, pch = 18, col = "#FF4500", bg = "#FF4500", cex = 2.5)
text(2.5, y_pos, "Disease Progression", cex = 1, adj = 0, font = 2)

# Resection (Blue Diamond)
y_pos <- y_pos - 0.6
points(1.5, y_pos, pch = 18, col = "#0000FF", bg = "#0000FF", cex = 2.5)
text(2.5, y_pos, "Resection", cex = 1, adj = 0, font = 2)

# Death (Red X)
y_pos <- y_pos - 0.6
points(1.5, y_pos, pch = 4, col = "#FF0000", bg = "#FF0000", cex = 2.5, lwd = 3)
text(2.5, y_pos, "Death", cex = 1, adj = 0, font = 2)

# Ongoing (Green Circle)
y_pos <- y_pos - 0.6
points(1.5, y_pos, pch = 16, col = "#008000", bg = "#008000", cex = 2.5)
text(2.5, y_pos, "Ongoing", cex = 1, adj = 0, font = 2)

# Radiation Therapy (Black Mesh)
y_pos <- y_pos - 0.8
rect(1, y_pos - 0.2, 2, y_pos + 0.2, col = "white", border = "black")
rect(1, y_pos - 0.2, 2, y_pos + 0.2, 
     col = rgb(0, 0, 0, 0.5), border = "#000000", density = 20, angle = 45, lwd = 2)
text(2.5, y_pos, "Radiation Therapy (overlay)", cex = 1, adj = 0, font = 2)

# Re-Radiation Therapy (Grey Mesh)
y_pos <- y_pos - 0.6
rect(1, y_pos - 0.2, 2, y_pos + 0.2, col = "white", border = "black")
rect(1, y_pos - 0.2, 2, y_pos + 0.2, 
     col = rgb(0.3, 0.3, 0.3, 0.5), border = "#333333", density = 20, angle = -45, lwd = 2)
text(2.5, y_pos, "Re-Radiation Therapy (overlay)", cex = 1, adj = 0, font = 2)

dev.off()

cat("Legend created: swimmer_plot_legend.png\n")
cat("Therapy types included:", length(therapy_names), "\n")
cat("Key markers included: 5\n")
