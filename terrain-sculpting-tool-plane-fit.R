# Required packages for R 4.3+
# install.packages(c("shiny", "plotly", "terra", "sf"))

library(shiny)
library(plotly)

# Helper: Check if sf is available for arbitrary polygon containment math
has_sf <- requireNamespace("sf", quietly = TRUE)

# --- Fitting Engine: Least-Squares Plane & Spatial Blending ---
fit_plane_to_points <- function(points_df) {
  model <- lm(z ~ x + y, data = points_df)
  coeffs <- coef(model)
  return(list(a = coeffs["x"], b = coeffs["y"], c = coeffs["(Intercept)"]))
}

apply_plane_to_matrix <- function(mat, points_df, blend_radius) {
  nr <- nrow(mat)
  nc <- ncol(mat)
  
  if (nrow(points_df) < 3) return(mat) 
  
  plane <- fit_plane_to_points(points_df)
  poly_x <- points_df$x
  poly_y <- points_df$y
  
  col_min <- max(1, floor(min(poly_x)))
  col_max <- min(nc, ceiling(max(poly_x)))
  row_min <- max(1, floor(min(poly_y)))
  row_max <- min(nr, ceiling(max(poly_y)))
  
  if (has_sf) {
    poly_coords <- rbind(points_df[, c("x", "y")], points_df[1, c("x", "y")]) 
    poly_sf <- sf::st_polygon(list(as.matrix(poly_coords)))
    poly_sfc <- sf::st_sfc(poly_sf)
  }
  
  for (r in row_min:row_max) {
    for (c in col_min:col_max) {
      is_inside <- FALSE
      dist_to_border <- 0
      
      if (has_sf) {
        pt_sf <- sf::st_point(c(c, r))
        is_inside <- as.logical(sf::st_contains(poly_sfc, pt_sf, sparse = FALSE)[1,1])
        if (!is_inside) {
          dist_to_border <- as.numeric(sf::st_distance(pt_sf, poly_sfc))
        }
      } else {
        is_inside <- (c >= col_min && c <= col_max && r >= row_min && r <= row_max)
        dist_to_border <- min(c - col_min, col_max - c, r - row_min, row_max - r)
      }
      
      target_z <- plane$a * c + plane$b * r + plane$c
      
      if (is_inside) {
        mat[r, c] <- target_z
      } else if (dist_to_border <= blend_radius && blend_radius > 0) {
        weight <- 1 - (dist_to_border / blend_radius)
        mat[r, c] <- (1 - weight) * mat[r, c] + (weight * target_z)
      }
    }
  }
  return(mat)
}

# --- Smoothing Engine ---
apply_smoothing <- function(mat, center_r, center_c, radius, strength) {
  nr <- nrow(mat)
  nc <- ncol(mat)
  r_min <- max(1, floor(center_r - radius))
  r_max <- min(nr, ceiling(center_r + radius))
  c_min <- max(1, floor(center_c - radius))
  c_max <- min(nc, ceiling(center_c + radius))
  mat_orig <- mat
  
  for (r in r_min:r_max) {
    for (c in c_min:c_max) {
      dist <- sqrt((r - center_r)^2 + (c - center_c)^2)
      if (dist <= radius) {
        falloff <- (1 - (dist / radius)^2)^2
        nr_min <- max(1, r - 1)
        nr_max <- min(nr, r + 1)
        nc_min <- max(1, c - 1)
        nc_max <- min(nc, c + 1)
        
        local_mean <- mean(mat_orig[nr_min:nr_max, nc_min:nc_max], na.rm = TRUE)
        blend_factor <- min(1, (strength / 10) * falloff)
        mat[r, c] <- (1 - blend_factor) * mat_orig[r, c] + (blend_factor * local_mean)
      }
    }
  }
  return(mat)
}

# --- Shiny UI ---
ui <- fluidPage(
  titlePanel("Interactive Terrain Smoothing & Surface Fitting Tool"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Load Terrain"),
      fileInput("dem_file", "Upload DEM (.tif, .asc, .csv)", accept = c(".tif", ".asc", ".csv")),
      
      div(
        style = "background-color: #fff3cd; color: #856404; border: 1px solid #ffeeba; padding: 10px; margin-bottom: 15px; border-radius: 4px; font-size: 11px;",
        strong("⚠️ Dimension Limits:"), br(),
        "• Recommended resolution: ", strong("500 x 500 cells"), "or less."
      ),
      
      actionButton("reset_btn", "Reset to Original", class = "btn-danger", width = "100%"),
      hr(),
      
      # Visual Indicator & Toggle Switch for Safe Panning/View Mode
      h4("2. Tool Safety Switch"),
      radioButtons("tool_engaged", "Tool Operational Status:",
                   choices = c("Active / Sculpt Mode" = "active", 
                               "Deactivated / View Mode" = "view"),
                   selected = "view"),
      
      # Conditionally color-code the warning alert container based on active status
      uiOutput("status_alert"),
      hr(),
      
      # Only show editor options if tool is actively engaged
      conditionalPanel(
        condition = "input.tool_engaged == 'active'",
        h4("3. Edit Modes"),
        radioButtons("tool_mode", "Active Tool:",
                     choices = c("Local Smoothing" = "smooth", "Surface Fitting" = "fit"),
                     selected = "smooth"),
        
        conditionalPanel(
          condition = "input.tool_mode == 'smooth'",
          sliderInput("brush_radius", "Smoothing Brush Radius (Cells):", min = 1, max = 25, value = 8),
          sliderInput("brush_strength", "Smoothing Strength:", min = 1, max = 10, value = 5, step = 0.5)
        ),
        
        conditionalPanel(
          condition = "input.tool_mode == 'fit'",
          helpText("1. Click 3+ points on the 3D surface to define your polygon boundary."),
          helpText("2. Click 'Fit & Flatten Plane' to execute."),
          br(),
          sliderInput("blend_radius", "Edge Transition Blend Radius (Cells):", min = 0, max = 15, value = 4),
          actionButton("fit_plane_btn", "Fit & Flatten Plane", class = "btn-success", width = "100%"),
          br(), br(),
          actionButton("clear_pts_btn", "Clear Selected Points", class = "btn-secondary", width = "100%")
        ),
        hr()
      ),
      
      h4("4. Export"),
      downloadButton("download_csv", "Export CSV", style = "width:100%;")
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
  
  terrain_data <- reactiveValues(
    original = volcano,
    current  = volcano,
    camera   = list(eye = list(x = 1.5, y = 1.5, z = 1.2)),
    selected_points = data.frame(x = numeric(), y = numeric(), z = numeric()) 
  )
  
  # Inject dynamic visual alert container regarding safe view mode
  output$status_alert <- renderUI({
    if (input$tool_engaged == "view") {
      div(
        style = "background-color: #d1ecf1; color: #0c5460; border: 1px solid #bee5eb; padding: 10px; border-radius: 4px; font-size: 11px;",
        strong("ℹ️ Safe View Mode Active:"), br(),
        "You can pan, rotate, and zoom the 3D map freely without applying changes or placing points."
      )
    } else {
      div(
        style = "background-color: #f8d7da; color: #721c24; border: 1px solid #f5c6cb; padding: 10px; border-radius: 4px; font-size: 11px;",
        strong("🔥 Sculpt Mode Active:"), br(),
        "Clicking directly on the 3D surface will alter the terrain or place points."
      )
    }
  })
  
  # DEM Ingest
  observeEvent(input$dem_file, {
    req(input$dem_file)
    ext <- tools::file_ext(input$dem_file$name)
    mat <- tryCatch({
      if (tolower(ext) == "csv") {
        as.matrix(read.csv(input$dem_file$datapath, header = FALSE))
      } else if (requireNamespace("terra", quietly = TRUE)) {
        rast_obj <- terra::rast(input$dem_file$datapath)
        terra::as.matrix(rast_obj, wide = TRUE)
      } else {
        showNotification("Install 'terra' to parse GeoTIFF matrices.", type = "error")
        return()
      }
    }, error = function(e) {
      showNotification(paste("File error:", e$message), type = "error")
      return(NULL)
    })
    
    req(mat)
    terrain_data$original <- mat
    terrain_data$current  <- mat
    terrain_data$selected_points <- data.frame(x = numeric(), y = numeric(), z = numeric())
  })
  
  # Reset
  observeEvent(input$reset_btn, {
    terrain_data$current <- terrain_data$original
    terrain_data$selected_points <- data.frame(x = numeric(), y = numeric(), z = numeric())
  })
  
  # Clear fit points
  observeEvent(input$clear_pts_btn, {
    terrain_data$selected_points <- data.frame(x = numeric(), y = numeric(), z = numeric())
  })
  
  # Save camera positioning on rotation
  observeEvent(event_data("plotly_relayout", source = "terrain_plot"), {
    relayout <- event_data("plotly_relayout", source = "terrain_plot")
    if (!is.null(relayout[["scene.camera"]])) {
      terrain_data$camera <- relayout[["scene.camera"]]
    }
  })
  
  # Handle interactive mouse click events
  observeEvent(event_data("plotly_click", source = "terrain_plot"), {
    # CRITICAL: Drop-out instantly if tool is not explicitly set to active sculpt mode
    req(input$tool_engaged == "active")
    
    click <- event_data("plotly_click", source = "terrain_plot")
    req(click)
    
    col_idx <- click$x + 1
    row_idx <- click$y + 1
    
    if (input$tool_mode == "smooth") {
      terrain_data$current <- apply_smoothing(
        mat      = terrain_data$current,
        center_r = row_idx,
        center_c = col_idx,
        radius   = input$brush_radius,
        strength = input$brush_strength
      )
    } else if (input$tool_mode == "fit") {
      new_pt <- data.frame(x = col_idx, y = row_idx, z = click$z)
      terrain_data$selected_points <- rbind(terrain_data$selected_points, new_pt)
    }
  })
  
  # Perform plane fit inside polygon boundary
  observeEvent(input$fit_plane_btn, {
    pts <- terrain_data$selected_points
    if (nrow(pts) < 3) {
      showNotification("Please select 3 or more points on the 3D surface first.", type = "error")
      return()
    }
    
    terrain_data$current <- apply_plane_to_matrix(
      mat          = terrain_data$current,
      points_df    = pts,
      blend_radius = input$blend_radius
    )
    terrain_data$selected_points <- data.frame(x = numeric(), y = numeric(), z = numeric())
    showNotification("Linear regression plane successfully fitted and blended.", type = "message")
  })
  
  # Render Plot
  output$terrain_3d <- renderPlotly({
    z_mat <- terrain_data$current
    pts <- terrain_data$selected_points
    
    p <- plot_ly(source = "terrain_plot") %>%
      add_trace(
        z = ~z_mat,
        type = "surface",
        colors = terrain.colors(50),
        contours = list(z = list(show = TRUE, usecolormap = TRUE, project = list(z = TRUE)))
      )
    
    # Overplot the user selected points / boundary line if in fitting mode
    if (nrow(pts) > 0 && input$tool_engaged == "active") {
      p <- p %>% add_trace(
        x = pts$x - 1,
        y = pts$y - 1,
        z = pts$z + 0.5, 
        type = "scatter3d",
        mode = "markers+lines",
        marker = list(color = "red", size = 6),
        line = list(color = "red", width = 3),
        name = "Fit Boundary"
      )
    }
    
    p %>% layout(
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
  
  # Debug Status Text
  output$click_info <- renderText({
    pts <- terrain_data$selected_points
    if (input$tool_engaged == "view") {
      "Safe View Mode: Drag to rotate, scroll to zoom, double click to reset camera perspective."
    } else if (input$tool_mode == "smooth") {
      "Mode: Smoothing. Click anywhere on the map to smooth that area."
    } else {
      if (nrow(pts) == 0) {
        "Mode: Surface Fitting. Click at least 3 points on the terrain to outline an area, then click 'Fit & Flatten Plane'."
      } else {
        sprintf("Mode: Surface Fitting. Points selected: %d\nLast selected point: X=%.1f, Y=%.1f", 
                nrow(pts), pts$x[nrow(pts)], pts$y[nrow(pts)])
      }
    }
  })
  
  # CSV Export
  output$download_csv <- downloadHandler(
    filename = function() { paste0("sculpted_terrain_", Sys.Date(), ".csv") },
    content = function(file) { write.table(terrain_data$current, file, sep = ",", row.names = FALSE, col.names = FALSE) }
  )
}

shinyApp(ui = ui, server = server)
