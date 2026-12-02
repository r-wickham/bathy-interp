# Required packages for R 4.3+
# install.packages(c("shiny", "plotly", "terra"))

library(shiny)
library(plotly)

# --- Helper Function: Terrain Modification Engine ---
modify_terrain <- function(mat, center_r, center_c, radius, mode, strength) {
  nr <- nrow(mat)
  nc <- ncol(mat)
  
  # Define bounding box for the brush to optimize calculation
  r_min <- max(1, floor(center_r - radius))
  r_max <- min(nr, ceiling(center_r + radius))
  c_min <- max(1, floor(center_c - radius))
  c_max <- min(nc, ceiling(center_c + radius))
  
  # Create a copy for reference during smoothing
  mat_orig <- mat
  
  for (r in r_min:r_max) {
    for (c in c_min:c_max) {
      # Calculate Euclidean distance from brush center
      dist <- sqrt((r - center_r)^2 + (c - center_c)^2)
      
      if (dist <= radius) {
        # Smooth Gaussian-like falloff from center (1 at center, 0 at edge)
        falloff <- (1 - (dist / radius)^2)^2
        
        if (mode == "Raise") {
          mat[r, c] <- mat_orig[r, c] + (strength * falloff)
          
        } else if (mode == "Lower") {
          mat[r, c] <- mat_orig[r, c] - (strength * falloff)
          
        } else if (mode == "Smooth") {
          # Extract 3x3 local neighborhood to compute local average
          nr_min <- max(1, r - 1)
          nr_max <- min(nr, r + 1)
          nc_min <- max(1, c - 1)
          nc_max <- min(nc, c + 1)
          
          local_mean <- mean(mat_orig[nr_min:nr_max, nc_min:nc_max], na.rm = TRUE)
          # Blend original height with local mean based on falloff & strength
          blend_factor <- min(1, (strength / 10) * falloff)
          mat[r, c] <- (1 - blend_factor) * mat_orig[r, c] + (blend_factor * local_mean)
        }
      }
    }
  }
  return(mat)
}

# --- Shiny User Interface ---
ui <- fluidPage(
  titlePanel("3D Interactive Terrain Sculpting Tool (R 4.3)"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Load Terrain"),
      fileInput("dem_file", "Upload DEM (.tif, .asc, .csv)",
                accept = c(".tif", ".asc", ".csv")),
      
      # Visual warning box for file size and grid dimensions
      div(
        style = "background-color: #fff3cd; color: #856404; border: 1px solid #ffeeba; padding: 10px; margin-bottom: 15px; border-radius: 4px; font-size: 11.5px;",
        strong("⚠️ Dimension & Size Limits:"), br(),
        "• Recommended resolution: ", strong("500 x 500 cells"), "or less.", br(),
        "• Larger files will cause WebGL lag or browser page crashes.", br(),
        "• Default shiny upload file limit is 5MB."
      ),
      
      actionButton("reset_btn", "Reset to Original Terrain", class = "btn-warning", width = "100%"),
      hr(),
      
      h4("2. Brush Settings"),
      radioButtons("tool_mode", "Operation Mode:",
                   choices = c("Raise", "Lower", "Smooth"),
                   selected = "Smooth", inline = TRUE),
      
      sliderInput("brush_radius", "Brush Radius (Grid Cells):",
                  min = 1, max = 20, value = 6, step = 1),
      
      sliderInput("brush_strength", "Tool Strength / Intensity:",
                  min = 1, max = 20, value = 5, step = 0.5),
      hr(),
      
      h4("3. Export"),
      downloadButton("download_csv", "Export Modified Terrain (.csv)", style = "width:100%;"),
      br(), br(),
      helpText("Tip: Click directly on any point on the 3D surface to apply the selected brush tool. Rotate and zoom using your mouse.")
    ),
    
    mainPanel(
      width = 9,
      plotlyOutput("terrain_3d", height = "750px"),
      verbatimTextOutput("click_info")
    )
  )
)

# --- Shiny Server Logic ---
server <- function(input, output, session) {
  
  # Reactive state storing original and active terrain matrices
  terrain_data <- reactiveValues(
    original = volcano,
    current  = volcano,
    camera   = list(eye = list(x = 1.5, y = 1.5, z = 1.2))
  )
  
  # Handle custom terrain file upload with threshold checks
  observeEvent(input$dem_file, {
    req(input$dem_file)
    ext <- tools::file_ext(input$dem_file$name)
    
    # Parse file to matrix
    mat <- tryCatch({
      if (tolower(ext) == "csv") {
        as.matrix(read.csv(input$dem_file$datapath, header = FALSE))
      } else if (requireNamespace("terra", quietly = TRUE)) {
        rast_obj <- terra::rast(input$dem_file$datapath)
        terra::as.matrix(rast_obj, wide = TRUE)
      } else {
        showNotification("Install the 'terra' package to load GeoTIFF/ASC files.", type = "error")
        return()
      }
    }, error = function(e) {
      showNotification(paste("Error reading file:", e$message), type = "error")
      return(NULL)
    })
    
    req(mat)
    
    # Proactive safety check for heavy coordinate meshes (e.g. 500x500 = 250,000 pts)
    total_cells <- nrow(mat) * ncol(mat)
    if (total_cells > 250000) {
      showNotification(
        sprintf("Warning: Uploaded grid is large (%d x %d = %s cells). Performance will be degraded.", 
                nrow(mat), ncol(mat), format(total_cells, big.mark=",")),
        type = "warning", duration = 10
      )
    }
    
    terrain_data$original <- mat
    terrain_data$current  <- mat
  })
  
  # Reset terrain to original state
  observeEvent(input$reset_btn, {
    terrain_data$current <- terrain_data$original
  })
  
  # Preserve user's 3D camera angle between edits
  observeEvent(event_data("plotly_relayout", source = "terrain_plot"), {
    relayout <- event_data("plotly_relayout", source = "terrain_plot")
    if (!is.null(relayout[["scene.camera"]])) {
      terrain_data$camera <- relayout[["scene.camera"]]
    }
  })
  
  # Capture 3D surface click and apply terrain modification
  observeEvent(event_data("plotly_click", source = "terrain_plot"), {
    click <- event_data("plotly_click", source = "terrain_plot")
    req(click)
    
    col_idx <- click$x + 1
    row_idx <- click$y + 1
    
    terrain_data$current <- modify_terrain(
      mat      = terrain_data$current,
      center_r = row_idx,
      center_c = col_idx,
      radius   = input$brush_radius,
      mode     = input$tool_mode,
      strength = input$brush_strength
    )
  })
  
  # Render the 3D Terrain Surface
  output$terrain_3d <- renderPlotly({
    z_mat <- terrain_data$current
    
    plot_ly(
      z = ~z_mat,
      type = "surface",
      source = "terrain_plot",
      colors = terrain.colors(50),
      contours = list(
        z = list(show = TRUE, usecolormap = TRUE, highlightcolor = "#ff0000", project = list(z = TRUE))
      )
    ) %>%
      layout(
        title = paste("Active Tool:", input$tool_mode, "| Radius:", input$brush_radius),
        scene = list(
          xaxis = list(title = "Column (X)"),
          yaxis = list(title = "Row (Y)"),
          zaxis = list(title = "Elevation (Z)"),
          camera = terrain_data$camera,
          aspectmode = "manual",
          aspectratio = list(x = 1, y = nrow(z_mat) / ncol(z_mat), z = 0.4)
        )
      ) %>%
      event_register("plotly_click") %>%
      event_register("plotly_relayout")
  })
  
  # Display last modified coordinate feedback
  output$click_info <- renderText({
    click <- event_data("plotly_click", source = "terrain_plot")
    if (is.null(click)) {
      "Click anywhere on the 3D surface to sculpt the terrain."
    } else {
      sprintf("Last Action: %s applied at Row %d, Col %d (Elevation: %.2f) | Radius: %d",
              input$tool_mode, click$y + 1, click$x + 1, click$z, input$brush_radius)
    }
  })
  
  # Export modified terrain as CSV
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("modified_terrain_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.table(terrain_data$current, file, sep = ",", row.names = FALSE, col.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
