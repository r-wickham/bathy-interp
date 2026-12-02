# Load required libraries (Compatible with R 4.3+)
library(shiny)
library(plotly)
library(terra)

# Allow up to 100 MB for high-resolution GeoTIFF uploads
options(shiny.maxRequestSize = 100 * 1024^2)

# 1. Initialize Baseline Terrain
initial_terrain <- volcano

# 2. Define UI
ui <- fluidPage(
  titlePanel("3D GeoTIFF Terrain Sculptor (Native-Resolution Export Engine)"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Terrain Ingestion"),
      fileInput(
        inputId = "terrain_file",
        label = "Upload GeoTIFF (.tif, .tiff) or CSV (.csv):",
        accept = c(".tif", ".tiff", ".csv")
      ),
      sliderInput(
        inputId = "max_dim",
        label = "Max 3D Working Grid Dimension (Speed):",
        min = 50,
        max = 350,
        value = 150,
        step = 25
      ),
      uiOutput("raster_info"),
      hr(),
      
      h4("2. Sculpting & Safe Navigation"),
      checkboxInput(
        inputId = "tool_active",
        label = "🟢 Activate Sculpting Tool (Uncheck to Orbit/Pan Safely)",
        value = FALSE
      ),
      
      radioButtons(
        inputId = "tool_mode",
        label = "Active Tool Mode:",
        choices = c(
          "Pull and Smooth (Point-Lock)" = "pull_smooth",
          "Smooth Terrain (Brush)"       = "smooth",
          "Raise Terrain (Brush)"        = "raise",
          "Lower Terrain (Brush)"        = "lower"
        ),
        selected = "pull_smooth"
      ),
      
      sliderInput(
        inputId = "brush_radius",
        label = "Modification / Brush Radius (Working Cells):",
        min = 1,
        max = 25,
        value = 6,
        step = 1
      ),
      
      # Brush mode controls
      conditionalPanel(
        condition = "input.tool_mode != 'pull_smooth'",
        sliderInput(
          inputId = "brush_strength",
          label = "Brush Strength / Elevation Delta:",
          min = 0.5,
          max = 20.0,
          value = 3.0,
          step = 0.5
        )
      ),
      
      # Pull and Smooth controls
      conditionalPanel(
        condition = "input.tool_mode == 'pull_smooth'",
        wellPanel(
          style = "background-color: #f8f9fa; border-left: 4px solid #d9534f;",
          h5(strong("🔴 Pull & Smooth Parameters")),
          uiOutput("anchor_status"),
          sliderInput(
            inputId = "pull_height",
            label = "Pull Height Offset (+/- Z):",
            min = -100,
            max = 100,
            value = 0,
            step = 1
          ),
          sliderInput(
            inputId = "smooth_passes",
            label = "Surrounding Smooth Passes:",
            min = 1,
            max = 10,
            value = 3,
            step = 1
          ),
          actionButton(
            inputId = "commit_pull",
            label = "Commit & Release Point",
            class = "btn-primary",
            width = "100%"
          )
        )
      ),
      hr(),
      
      h4("3. Camera & File Operations"),
      actionButton("reset_camera_btn", "🎥 Reset Camera View", class = "btn-info", width = "100%"),
      br(), br(),
      actionButton("reset_btn", "🔄 Reset Terrain Edits", class = "btn-warning", width = "100%"),
      br(), br(),
      downloadButton("download_tif", "Export Native-Res GeoTIFF (.tif)", class = "btn-success", style = "width:100%; margin-bottom: 8px;"),
      downloadButton("download_csv", "Export Working Matrix (.csv)", style = "width:100%;")
    ),
    
    mainPanel(
      width = 9,
      uiOutput("mode_banner"),
      plotlyOutput("terrain_plot", height = "800px")
    )
  )
)

# 3. Define Server Logic
server <- function(input, output, session) {
  
  # Reactive State Stores
  terrain_data     <- reactiveVal(initial_terrain)
  base_data        <- reactiveVal(initial_terrain)
  raster_template  <- reactiveVal(NULL) # Downsampled working SpatRaster (matches 3D matrix)
  orig_raster_full <- reactiveVal(NULL) # Original full-resolution SpatRaster for native export
  anchor_snapshot  <- reactiveVal(NULL)
  selected_point   <- reactiveVal(NULL)
  
  # Trigger used ONLY when a full plot initialization is needed
  init_trigger     <- reactiveVal(1)
  
  # In-Place WebGL Updater via plotlyProxy (Preserves 3D Camera & Updates Red Sphere)
  update_3d_surface_inplace <- function(z_mat, pt = NULL) {
    proxy <- plotlyProxy("terrain_plot", session)
    
    # 1. Restyle Trace 0 (Surface Z matrix) in-place
    plotlyProxyInvoke(
      proxy,
      "restyle",
      list(z = list(z_mat)),
      list(0L)
    )
    
    # 2. Restyle Trace 1 (3D Red Sphere Marker) in-place
    if (is.null(pt)) {
      plotlyProxyInvoke(
        proxy,
        "restyle",
        list(x = list(list()), y = list(list()), z = list(list())),
        list(1L)
      )
    } else {
      elev_range <- max(z_mat, na.rm = TRUE) - min(z_mat, na.rm = TRUE)
      z_offset   <- max(0.5, elev_range * 0.015)
      plotlyProxyInvoke(
        proxy,
        "restyle",
        list(
          x = list(list(pt$col - 1)),
          y = list(list(pt$row - 1)),
          z = list(list(z_mat[pt$row, pt$col] + z_offset))
        ),
        list(1L)
      )
    }
  }
  
  # Explicit Camera Reset Button
  observeEvent(input$reset_camera_btn, {
    init_trigger(init_trigger() + 1)
  })
  
  # Pull and Smooth Algorithm
  apply_pull_and_smooth <- function(base_mat, pt, r, delta_h, passes) {
    z_mod  <- base_mat
    n_rows <- nrow(z_mod)
    n_cols <- ncol(z_mod)
    
    r_min <- max(1, pt$row - r)
    r_max <- min(n_rows, pt$row + r)
    c_min <- max(1, pt$col - r)
    c_max <- min(n_cols, pt$col + r)
    
    # Step 1: Radial Gaussian height offset
    for (i in r_min:r_max) {
      for (j in c_min:c_max) {
        dist <- sqrt((i - pt$row)^2 + (j - pt$col)^2)
        if (dist <= r) {
          weight <- exp(-(dist^2) / (2 * (r / 2.2)^2))
          z_mod[i, j] <- z_mod[i, j] + (delta_h * weight)
        }
      }
    }
    
    # Step 2: Iterative surrounding terrain smoothing
    if (passes > 0) {
      for (p in seq_len(passes)) {
        z_temp <- z_mod
        for (i in r_min:r_max) {
          for (j in c_min:c_max) {
            dist <- sqrt((i - pt$row)^2 + (j - pt$col)^2)
            if (dist <= r) {
              nb_r <- max(1, i - 1):min(n_rows, i + 1)
              nb_c <- max(1, j - 1):min(n_cols, j + 1)
              local_mean <- mean(z_temp[nb_r, nb_c], na.rm = TRUE)
              edge_taper <- 1 - (dist / (r + 1))
              blend <- 0.5 * edge_taper
              z_mod[i, j] <- (1 - blend) * z_temp[i, j] + (blend * local_mean)
            }
          }
        }
      }
    }
    return(z_mod)
  }
  
  # File Upload Handler
  observeEvent(list(input$terrain_file, input$max_dim), {
    req(input$terrain_file)
    file_path <- input$terrain_file$datapath
    file_ext  <- tolower(tools::file_ext(input$terrain_file$name))
    
    if (file_ext %in% c("tif", "tiff")) {
      # Read full-resolution native GeoTIFF (Band 1) and force into memory
      r_orig <- tryCatch(terra::rast(file_path)[[1]] * 1, error = function(e) NULL)
      validate(need(!is.null(r_orig), "Invalid GeoTIFF file."))
      
      # Save full-resolution raster for native resampling on export
      orig_raster_full(r_orig)
      
      # Create working copy for 3D WebGL viewport
      r_work   <- r_orig
      max_side <- max(nrow(r_work), ncol(r_work))
      if (max_side > input$max_dim) {
        agg_factor <- ceiling(max_side / input$max_dim)
        r_work <- terra::aggregate(r_work, fact = agg_factor, fun = "mean", na.rm = TRUE)
      }
      
      mat <- as.matrix(r_work, wide = TRUE)
      if (any(is.na(mat))) {
        min_val <- min(mat, na.rm = TRUE)
        if (is.infinite(min_val)) min_val <- 0
        mat[is.na(mat)] <- min_val
      }
      
      elev_span <- max(mat, na.rm = TRUE) - min(mat, na.rm = TRUE)
      max_pull  <- max(20, round(elev_span * 0.5))
      updateSliderInput(session, "pull_height", min = -max_pull, max = max_pull, value = 0)
      
      raster_template(r_work)
      terrain_data(mat)
      base_data(mat)
      
    } else if (file_ext == "csv") {
      loaded_mat <- as.matrix(read.csv(file_path, header = FALSE))
      if (is.numeric(loaded_mat)) {
        orig_raster_full(NULL)
        raster_template(NULL)
        terrain_data(loaded_mat)
        base_data(loaded_mat)
      }
    }
    
    selected_point(NULL)
    anchor_snapshot(NULL)
    init_trigger(init_trigger() + 1)
  }, ignoreInit = TRUE)
  
  # Reset Terrain Edits (In-place)
  observeEvent(input$reset_btn, {
    base_mat <- base_data()
    terrain_data(base_mat)
    selected_point(NULL)
    anchor_snapshot(NULL)
    updateSliderInput(session, "pull_height", value = 0)
    update_3d_surface_inplace(base_mat, NULL)
  })
  
  # Commit & Release Point in Pull & Smooth
  observeEvent(input$commit_pull, {
    selected_point(NULL)
    anchor_snapshot(NULL)
    updateSliderInput(session, "pull_height", value = 0)
    update_3d_surface_inplace(terrain_data(), NULL)
  })
  
  # Clear red sphere marker in-place when toggling tool active state or switching modes
  observeEvent(list(input$tool_active, input$tool_mode), {
    selected_point(NULL)
    anchor_snapshot(NULL)
    updateSliderInput(session, "pull_height", value = 0)
    update_3d_surface_inplace(terrain_data(), NULL)
  }, ignoreInit = TRUE)
  
  # Raster Metadata Display (Shows both Working Grid and Original Native Resolution)
  output$raster_info <- renderUI({
    r_orig <- orig_raster_full()
    r_work <- raster_template()
    mat    <- terrain_data()
    
    if (!is.null(r_orig) && !is.null(r_work)) {
      crs_name <- ifelse(terra::crs(r_orig) == "", "Unprojected / Local", terra::crs(r_orig, describe = TRUE)$name)
      orig_res <- round(terra::res(r_orig), 4)
      div(
        style = "font-size: 0.85em; color: #2b542c; background: #e8f5e9; padding: 8px; border-radius: 4px;",
        strong("🗺️ GeoTIFF Active:"), br(),
        paste0("Native Grid: ", nrow(r_orig), " x ", ncol(r_orig), " cells"), br(),
        paste0("Native Res: ", orig_res[1], " x ", orig_res[2]), br(),
        paste0("3D Working Grid: ", nrow(mat), " x ", ncol(mat), " cells"), br(),
        paste0("CRS: ", crs_name)
      )
    } else {
      div(
        style = "font-size: 0.85em; color: #555;",
        paste0("Grid: ", nrow(mat), " x ", ncol(mat), " cells (Local Matrix)")
      )
    }
  })
  
  # Anchor Status Display
  output$anchor_status <- renderUI({
    pt <- selected_point()
    if (is.null(pt)) {
      p(style = "color: #6c757d; font-size: 0.9em;", "ℹ️ Click any point on the 3D terrain to highlight with a red sphere and lock.")
    } else {
      z_val <- round(terrain_data()[pt$row, pt$col], 2)
      p(style = "color: #d9534f; font-weight: bold; font-size: 0.9em;",
        paste0("🔴 Sphere Locked: Row ", pt$row, ", Col ", pt$col, " (Elev: ", z_val, ")"))
    }
  })
  
  # Top Mode Banner
  output$mode_banner <- renderUI({
    if (input$tool_active) {
      div(
        style = "background-color: #d9534f; color: white; padding: 8px 12px; border-radius: 4px; margin-bottom: 8px; font-weight: bold;",
        "⚠️ SCULPT MODE ACTIVE: Clicks update elevation in-place (Camera stays 100% locked)."
      )
    } else {
      div(
        style = "background-color: #5cb85c; color: white; padding: 8px 12px; border-radius: 4px; margin-bottom: 8px; font-weight: bold;",
        "🔒 NAVIGATION MODE (SAFE): Sculpting disabled. Click and drag freely to orbit, pan, and zoom."
      )
    }
  })
  
  # Initial 3D Plot Render (Runs ONLY on startup, new file load, or explicit camera reset)
  output$terrain_plot <- renderPlotly({
    init_trigger()
    z_mat <- isolate(terrain_data())
    
    plot_ly(source = "terrain_surface") %>%
      # Trace 0: 3D Elevation Surface
      add_trace(
        z = z_mat,
        type = "surface",
        colorscale = "Earth",
        contours = list(
          z = list(show = TRUE, usecolormap = TRUE, highlightcolor = "#ff0000", project = list(z = TRUE))
        ),
        name = "Terrain"
      ) %>%
      # Trace 1: 3D Red Sphere Marker
      add_trace(
        x = numeric(0),
        y = numeric(0),
        z = numeric(0),
        type = "scatter3d",
        mode = "markers",
        marker = list(
          size = 10,
          color = "#ff0000",
          symbol = "circle",
          opacity = 1.0,
          line = list(color = "#ffffff", width = 1.5)
        ),
        name = "Selected Point",
        hoverinfo = "none",
        showlegend = FALSE
      ) %>%
      layout(
        scene = list(
          xaxis = list(title = "X (Columns)"),
          yaxis = list(title = "Y (Rows)"),
          zaxis = list(title = "Elevation (Z)"),
          aspectmode = "manual",
          aspectratio = list(x = 1, y = nrow(z_mat) / ncol(z_mat), z = 0.35)
        )
      ) %>%
      event_register("plotly_click")
  })
  
  # Handle 3D Surface Clicks -> Pushes updates via plotlyProxyInvoke("restyle")
  observeEvent(event_data("plotly_click", source = "terrain_surface"), {
    req(input$tool_active)
    
    click_info <- event_data("plotly_click", source = "terrain_surface")
    req(click_info)
    
    # Ignore clicks that land directly on Trace 1 (the red sphere itself)
    if (!is.null(click_info$curveNumber) && click_info$curveNumber != 0) {
      return()
    }
    
    col_center <- round(click_info$x) + 1
    row_center <- round(click_info$y) + 1
    
    z_mat  <- terrain_data()
    n_rows <- nrow(z_mat)
    n_cols <- ncol(z_mat)
    
    if (row_center < 1 || row_center > n_rows || col_center < 1 || col_center > n_cols) {
      return()
    }
    
    # Branch 1: Pull and Smooth -> Lock Point & Place Red Sphere via Proxy
    if (input$tool_mode == "pull_smooth") {
      pt <- list(row = row_center, col = col_center)
      anchor_snapshot(z_mat)
      selected_point(pt)
      updateSliderInput(session, "pull_height", value = 0)
      update_3d_surface_inplace(z_mat, pt)
      return()
    }
    
    # Branch 2: Direct Brush Modes (Raise, Lower, Smooth)
    r        <- input$brush_radius
    strength <- input$brush_strength
    
    r_min <- max(1, row_center - r)
    r_max <- min(n_rows, row_center + r)
    c_min <- max(1, col_center - r)
    c_max <- min(n_cols, col_center + r)
    
    z_new <- z_mat
    
    for (i in r_min:r_max) {
      for (j in c_min:c_max) {
        dist <- sqrt((i - row_center)^2 + (j - col_center)^2)
        if (dist <= r) {
          weight <- exp(-(dist^2) / (2 * (r / 2)^2))
          if (input$tool_mode == "raise") {
            z_new[i, j] <- z_mat[i, j] + (strength * weight)
          } else if (input$tool_mode == "lower") {
            z_new[i, j] <- z_mat[i, j] - (strength * weight)
          } else if (input$tool_mode == "smooth") {
            nb_r <- max(1, i - 1):min(n_rows, i + 1)
            nb_c <- max(1, j - 1):min(n_cols, j + 1)
            local_mean <- mean(z_mat[nb_r, nb_c], na.rm = TRUE)
            blend_factor <- min(1.0, (strength / 10.0) * weight)
            z_new[i, j] <- (1 - blend_factor) * z_mat[i, j] + (blend_factor * local_mean)
          }
        }
      }
    }
    
    terrain_data(z_new)
    update_3d_surface_inplace(z_new, NULL)
  })
  
  # Live Pull & Smooth Slider Updates -> Moves Both Surface & Red Sphere In-Place
  observeEvent(list(input$pull_height, input$brush_radius, input$smooth_passes), {
    req(input$tool_mode == "pull_smooth")
    pt   <- selected_point()
    snap <- anchor_snapshot()
    req(pt, snap)
    
    updated_mat <- apply_pull_and_smooth(
      base_mat = snap,
      pt       = pt,
      r        = input$brush_radius,
      delta_h  = input$pull_height,
      passes   = input$smooth_passes
    )
    
    terrain_data(updated_mat)
    update_3d_surface_inplace(updated_mat, pt)
  }, ignoreInit = TRUE)
  
  # Export Georeferenced GeoTIFF Resampled to Original Native Resolution
  output$download_tif <- downloadHandler(
    filename = function() {
      paste0("sculpted_terrain_native_res_", Sys.Date(), ".tif")
    },
    content = function(file) {
      withProgress(message = "Resampling to native GeoTIFF resolution...", value = 0.3, {
        mat_curr <- terrain_data()
        mat_base <- base_data()
        r_work   <- raster_template()
        r_orig   <- orig_raster_full()
        
        if (!is.null(r_orig) && !is.null(r_work)) {
          # Check if the working grid was downsampled relative to the original raster
          if (nrow(r_orig) == nrow(r_work) && ncol(r_orig) == ncol(r_work)) {
            # Same resolution: apply delta directly to preserve original NA masks
            delta_mat <- mat_curr - mat_base
            r_delta   <- r_work
            terra::values(r_delta) <- as.vector(t(delta_mat))
            r_out <- r_orig + r_delta
          } else {
            # Downsampled working grid: compute elevation delta on working grid,
            # bilinearly resample the delta to the original high-res grid, and add to original DEM
            delta_mat <- mat_curr - mat_base
            r_delta   <- r_work
            terra::values(r_delta) <- as.vector(t(delta_mat))
            
            incProgress(0.4, detail = "Interpolating elevation changes to native grid...")
            r_delta_native <- terra::resample(r_delta, r_orig, method = "bilinear")
            r_delta_native[is.na(r_delta_native)] <- 0
            
            # Add resampled delta to original full-resolution raster
            r_out <- r_orig + r_delta_native
          }
        } else {
          # Fallback if no GeoTIFF was loaded (e.g., default volcano or CSV)
          r_out <- terra::rast(mat_curr)
        }
        
        # Test process for resampling - don't want 
        terra::values(r_work) <- as.vector(t(mat_curr))
        r_out <- terra::resample(r_work, r_orig, method = "bilinear")
        
        incProgress(0.2, detail = "Writing GeoTIFF to disk...")
        terra::writeRaster(r_out, file, overwrite = TRUE)
      })
    }
  )
  
  # Export Working CSV Matrix
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("sculpted_terrain_working_matrix_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.table(terrain_data(), file, sep = ",", row.names = FALSE, col.names = FALSE)
    }
  )
}

# 4. Run Application
shinyApp(ui = ui, server = server)
