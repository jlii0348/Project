# Function to generate the temperature plot
generate_line_plot <- function(city_data, city_name) {
  # Create a temporary file for the plot
  temp_plot_file <- tempfile(fileext = ".png")
  
  # Generate the plot
  png(temp_plot_file, width = 400, height = 300)
  plot(city_data$month, city_data$temperature_avg, type = "b", 
       xlab = "Month", ylab = "Average Max Temperature (°C)", 
       main = paste("Average Max Temperature for", city_name),
       xaxt = "n")
  axis(1, at = 1:7, labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul"))
  dev.off()
  
  return(temp_plot_file)
}

