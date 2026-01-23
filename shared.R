# --- Data Loading ---
# In a real scenario, you would load your CSV/Database here
# For this example, we assume 'obj' is your main dataframe
# params <- yaml::read_yaml("parameters.yml")

# Mock data for demonstration - Replace with your actual data loading
# obj <- read.csv("your_data.csv") 

# Extract unique supplier names for the UI
snames <- sort(unique(obj$SUPPLIER_NAME))

# --- Dictionary Definitions ---
unit_dict <- c(
  "Acre-Feet" = 0.00000306888,
  "Gallons" = 1,
  "Hundred Cubic Feet" = 0.0133681,
  "Million Gallons" = 0.000001
)

display_color_dict <- c(
  "Reported Use" = "#1f77b4",
  "Objective" = "#ff7f0e",
  "SBx7-7" = "#2ca02c",
  "Final Objective" = "#d62728",
  "EXCL_DEMANDS_GAL" = "#7f7f7f"
  # Add specific variable colors here as needed
)

# --- Helper Functions ---

subset_supplier <- function(selected_names, include_outliers) {
  # Logic to filter your 'obj' dataframe
  osub <- obj %>% filter(SUPPLIER_NAME %in% selected_names)
  
  # Example outlier logic (placeholder)
  if (include_outliers == "No") {
    # osub <- osub %>% filter(...) 
  }
  
  return(list(osub = osub))
}

create_plotly_figure <- function(data, unit_label, category_order, color_map) {
  plot_ly(data, 
          x = ~factor(Category, levels = category_order), 
          y = ~value, 
          type = 'bar', 
          color = ~Variable, 
          colors = "Paired", # Or use color_map
          text = ~paste(round(value, 2), unit_label),
          hoverinfo = 'text') %>%
    layout(
      barmode = 'stack',
      xaxis = list(title = ""),
      yaxis = list(title = unit_label),
      legend = list(orientation = 'h', y = -0.2)
    )
}