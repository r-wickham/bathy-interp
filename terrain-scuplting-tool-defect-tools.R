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
  titlePanel("3D GeoTIFF Terrain Sculptor & DEM Defect Repair Suite (R 4.3)"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Terrain Ingestion & Global Repair"),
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
      checkboxInput(
        inputId = "interp_na_on_load",
        label = "🩹 Auto-Interpolate Missing (NA) Voids on Load",
        value = TRUE
      ),
      uiOutput("raster_info"),
      hr(),
      
      h4("2. Sculpting & Defect Repair Tools"),
      checkboxInput(
        inputId = "tool_active",
        label = "🟢 Activate Sculpting Tool (Uncheck to Orbit/Pan Safely)",
        value = FALSE
      ),
      
      radioButtons(
        inputId = "tool_mode",
        label = "Active Tool Mode:",
        choices = c(
          "Set Cell Elevation (Point & Click Brush)" = "set_elev",
          "Polygon Constant Elevation"               = "poly_flat",
          "Smooth Terrain (Brush)"                   = "smooth",
          "Raise Terrain (Brush)"                    = "raise",
          "Lower Terrain (Brush)"                    = "lower",
          "🩹 Patch Void / Missing Data (IDW Brush)" = "idw_patch",
          "⚡ Despike Outliers (Median Filter Brush)" = "despike",
          "📏 Two-Point Linear Grade / Channel"      = "linear_grade"
        ),
        selected = "set_elev"
      ),
      
      # Shared Brush Width Control for all Brush/Line Modes (0 = Single Individual Cell)
      conditionalPanel(
        condition = "input.tool_mode != 'poly_flat'",
        sliderInput(
          inputId = "brush_radius",
          label = "Brush / Channel Radius (0 = Single Cell):",
          min = 0,
          max = 25,
          value = 3,
          step = 1
        )
      ),
      
      # Set Cell Elevation (Point-and-Click Brush) Controls
      conditionalPanel(
        condition = "input.tool_mode == 'set_elev'",
        wellPanel(
          style = "background-color: #f8f9fa; border-left: 4px solid #5cb85c;",
          h5(strong("🎯 Set Cell Elevation Controls")),
          checkboxInput(
            inputId = "sample_elev_mode",
            label = "💧 Eyedropper: Sample Elevation on Click",
            value = FALSE
          ),
          numericInput(
            inputId = "brush_elev_num",
            label = "Target Cell Elevation (Z):",
            value = 130,
            step = 0.5
          ),
          sliderInput(
            inputId = "brush_elev_slider",
            label = "Adjust Target Elevation:",
            min = 50,
            max = 250,
            value = 130,
            step = 0.5
          ),
          checkboxInput(
            inputId = "feather_set_elev",
            label = "Feather Outer Brush Edges (When Radius > 0)",
            value = FALSE
          )
        )
      ),
      
      # Standard Brush Strength (only for Smooth, Raise, Lower)
      conditionalPanel(
        condition = "input.tool_mode == 'smooth' || input.tool_mode == 'raise' || input.tool_mode == 'lower'",
        sliderInput(
          inputId = "brush_strength",
          label = "Brush Strength / Elevation Delta:",
          min = 0.5,
          max = 20.0,
          value = 3.0,
          step = 0.5
        )
      ),
      
      # IDW Void / Missing-Data Patch Controls
      conditionalPanel(
        condition = "input.tool_mode == 'idw_patch'",
        wellPanel(
          style = "background-color: #f8f9fa; border-left: 4px solid #17a2b8;",
          h5(strong("🩹 IDW Void Patch Parameters")),
          p(style = "font-size: 0.85em; color: #555;",
            "Erases corrupted cells inside the brush radius and interpolates a clean surface from surrounding valid boundary cells."),
          sliderInput(
            inputId = "idw_power",
            label = "IDW Distance Decay Power (p):",
            min = 1.0,
            max = 4.0,
            value = 2.0,
            step = 0.5
          )
        )
      ),
      
      # Despike Outlier Filter Controls
      conditionalPanel(
        condition = "input.tool_mode == 'despike'",
        wellPanel(
          style = "background-color: #f8f9fa; border-left: 4px solid #fd7e14;",
          h5(strong("⚡ Outlier Despiker Parameters")),
          p(style = "font-size: 0.85em; color: #555;",
            "Replaces only anomalous spikes or sinkholes exceeding the local Median threshold with the local median elevation."),
          sliderInput(
            inputId = "despike_thresh",
            label = "Outlier Sensitivity (MAD Multiplier):",
            min = 0.5,
            max = 5.0,
            value = 2.0,
            step = 0.5
          ),
          actionButton(
            inputId = "global_despike_btn",
            label = "⚡ Run Auto-Despike on Entire Grid",
            class = "btn-warning",
            width = "100%"
          )
        )
      ),
      
      # Two-Point Linear Grade / Culvert Channel Controls
      conditionalPanel(
        condition = "input.tool_mode == 'linear_grade'",
        wellPanel(
          style = "background-color: #f8f9fa; border-left: 4px solid #6f42c1;",
          h5(strong("📏 Two-Point Linear Grade / Channel")),
          uiOutput("line_status"),
          checkboxInput(
            inputId = "feather_line_banks",
            label = "Smooth Channel Side Banks",
            value = TRUE
          ),
          actionButton(
            inputId = "cancel_line_btn",
            label = "🗑️ Cancel Start Point",
            class = "btn-default",
            width = "100%"
          )
        )
      ),
      
      # Polygon Constant-Elevation Controls
      conditionalPanel(
        condition = "input.tool_mode == 'poly_flat'",
        wellPanel(
          style = "background-color: #f8f9fa; border-left: 4px solid #d9534f;",
          h5(strong("📐 Polygon Grading Controls")),
          uiOutput("poly_status"),
          numericInput(
            inputId = "poly_elev_num",
            label = "Exact Target Elevation (Z):",
            value = 130,
            step = 1
          ),
          sliderInput(
            inputId = "poly_elev_slider",
            label = "Adjust Target Elevation (Live Preview):",
            min = 50,
            max = 250,
            value = 130,
            step = 0.5
          ),
          sliderInput(
            inputId = "poly_edge_smooth",
            label = "Perimeter Bank Smoothing Passes:",
            min = 0,
            max = 8,
            value = 1,
            step = 1
          ),
          fluidRow(
            column(6, actionButton("undo_vertex", "↩️ Undo Pt", class = "btn-default", width = "100%")),
            column(6, actionButton("clear_poly", "🗑️ Cancel", class = "btn-danger", width = "100%"))
          ),
          br(),
          actionButton(
            inputId = "commit_poly",
            label = "✅ Commit Polygon Pad",
            class = "btn-primary",
            width = "100%"
          )
        )
      ),
      hr(),
      
      h4("3. History, Camera & Export"),
      fluidRow(
        column(6, actionButton("undo_edit_btn", "⏪ Undo Edit", class = "btn-default", width = "100%")),
        column(6, actionButton("reset_camera_btn", "🎥 Reset Cam", class = "btn-info", width = "100%"))
      ),
      br(),
      actionButton("reset_btn", "🔄 Reset All Terrain Edits", class = "btn-warning", width = "100%"),
      br(), br(),
      
      # Threshold Control for Delta vs. Direct Surface Replacement on Export
      wellPanel(
        style = "background-color: #eef6ff; border-left: 4px solid #0275d8; padding: 10px;",
        numericInput(
          inputId = "export_delta_thresh",
          label = "🛡️ Max Delta Threshold for Original Overlay (|ΔZ|):",
          value = 1.0,
          min = 0.0,
          step = 0.25
        ),
        p(style = "font-size: 0.8em; color: #444; margin-bottom: 0;",
          "Cells modified by ≤ this amount overlay ΔZ onto the original raster. Cells modified by > this amount directly use the clean sculpted surface so old raster errors are not mapped back.")
      ),
      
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
  raster_template  <- reactiveVal(NULL) # Downsampled working SpatRaster
  orig_raster_full <- reactiveVal(NULL) # Original full-resolution SpatRaster for native export
  na_cell_count    <- reactiveVal(0)    # Tracks how many missing/NA cells were repaired on load
  
  # Undo History Stack (Stores up to 15 previous matrices)
  undo_stack       <- reactiveVal(list())
  
  # Polygon & Linear Grade State Stores
  poly_snapshot    <- reactiveVal(NULL)
  poly_pts         <- reactiveVal(list())
  line_start_pt    <- reactiveVal(NULL)
  
  # Trigger used ONLY when a full plot initialization is needed
  init_trigger     <- reactiveVal(1)
  
  # Helper: Push current terrain state to Undo Stack before modifying
  push_undo_state <- function(mat) {
    stack <- undo_stack()
    if (length(stack) >= 15) {
      stack <- stack[-1]
    }
    stack[[length(stack) + 1]] <- mat
    undo_stack(stack)
  }
  
  # Helper: Pure-R Ray-Casting Point-in-Polygon Check
  points_in_polygon <- function(rows, cols, vert_rows, vert_cols) {
    n_verts <- length(vert_rows)
    inside  <- rep(FALSE, length(rows))
    j <- n_verts
    for (i in seq_len(n_verts)) {
      yi <- vert_rows[i]; xi <- vert_cols[i]
      yj <- vert_rows[j]; xj <- vert_cols[j]
      
      intersect <- ((yi > rows) != (yj > rows)) &
        (cols < (xj - xi) * (rows - yi) / (yj - yi + 1e-12) + xi)
      inside <- xor(inside, intersect)
      j <- i
    }
    return(inside)
  }
  
  # Helper: Apply Constant Elevation inside Polygon + Optional Perimeter Bank Smoothing
  apply_polygon_elevation <- function(base_mat, pts, target_z, smooth_passes) {
    if (length(pts) < 3) return(base_mat)
    
    z_mod  <- base_mat
    n_rows <- nrow(z_mod)
    n_cols <- ncol(z_mod)
    
    v_rows <- sapply(pts, `[[`, "row")
    v_cols <- sapply(pts, `[[`, "col")
    
    pad   <- max(2, smooth_passes + 2)
    r_min <- max(1, floor(min(v_rows)) - pad)
    r_max <- min(n_rows, ceiling(max(v_rows)) + pad)
    c_min <- max(1, floor(min(v_cols)) - pad)
    c_max <- min(n_cols, ceiling(max(v_cols)) + pad)
    
    grid_df <- expand.grid(r = r_min:r_max, c = c_min:c_max)
    in_poly <- points_in_polygon(grid_df$r, grid_df$c, v_rows, v_cols)
    
    poly_mask <- matrix(FALSE, nrow = n_rows, ncol = n_cols)
    inside_cells <- grid_df[in_poly, , drop = FALSE]
    if (nrow(inside_cells) > 0) {
      poly_mask[cbind(inside_cells$r, inside_cells$c)] <- TRUE
    }
    poly_mask[cbind(v_rows, v_cols)] <- TRUE
    
    z_mod[poly_mask] <- target_z
    
    if (smooth_passes > 0) {
      for (p in seq_len(smooth_passes)) {
        z_temp <- z_mod
        for (i in r_min:r_max) {
          for (j in c_min:c_max) {
            if (!poly_mask[i, j]) {
              nb_r <- max(1, i - 1):min(n_rows, i + 1)
              nb_c <- max(1, j - 1):min(n_cols, j + 1)
              z_mod[i, j] <- 0.4 * z_temp[i, j] + 0.6 * mean(z_temp[nb_r, nb_c], na.rm = TRUE)
            }
          }
        }
        z_mod[poly_mask] <- target_z
      }
    }
    
    return(z_mod)
  }
  
  # Helper: Apply Two-Point Linear Grade / Culvert Trench
  apply_two_point_grade <- function(z_mat, pt1, pt2, r, smooth_banks = TRUE) {
    z_new  <- z_mat
    n_rows <- nrow(z_mat)
    n_cols <- ncol(z_mat)
    
    z1 <- z_mat[pt1$row, pt1$col]
    z2 <- z_mat[pt2$row, pt2$col]
    
    pad   <- max(2, r + 2)
    r_min <- max(1, min(pt1$row, pt2$row) - pad)
    r_max <- min(n_rows, max(pt1$row, pt2$row) + pad)
    c_min <- max(1, min(pt1$col, pt2$col) - pad)
    c_max <- min(n_cols, max(pt1$col, pt2$col) + pad)
    
    dx <- pt2$col - pt1$col
    dy <- pt2$row - pt1$row
    len_sq <- dx^2 + dy^2
    
    if (len_sq == 0) {
      z_new[pt1$row, pt1$col] <- z2
      return(z_new)
    }
    
    width_tol <- max(0.6, r)
    
    for (i in r_min:r_max) {
      for (j in c_min:c_max) {
        t_proj <- ((j - pt1$col) * dx + (i - pt1$row) * dy) / len_sq
        t_clamped <- max(0, min(1, t_proj))
        
        proj_c <- pt1$col + t_clamped * dx
        proj_r <- pt1$row + t_clamped * dy
        
        dist <- sqrt((j - proj_c)^2 + (i - proj_r)^2)
        if (dist <= width_tol) {
          target_z <- z1 + t_clamped * (z2 - z1)
          if (r <= 1 || !smooth_banks) {
            z_new[i, j] <- target_z
          } else {
            if (dist <= r * 0.5) {
              z_new[i, j] <- target_z
            } else {
              w <- 1 - ((dist - r * 0.5) / (r * 0.5 + 1e-6))
              w <- max(0, min(1, w))
              z_new[i, j] <- (1 - w) * z_mat[i, j] + w * target_z
            }
          }
        }
      }
    }
    return(z_new)
  }
  
  # In-Place WebGL Updater via plotlyProxy (Preserves 3D Camera & Draws Markers/Polygon)
  update_3d_surface_inplace <- function(z_mat, pts = list()) {
    proxy <- plotlyProxy("terrain_plot", session)
    
    # 1. Restyle Trace 0 (Surface Z matrix) in-place
    plotlyProxyInvoke(
      proxy,
      "restyle",
      list(z = list(z_mat)),
      list(0L)
    )
    
    # 2. Restyle Trace 1 (3D Red Sphere Vertices + Yellow Perimeter Line)
    if (length(pts) == 0) {
      plotlyProxyInvoke(
        proxy,
        "restyle",
        list(x = list(list()), y = list(list()), z = list(list())),
        list(1L)
      )
    } else {
      elev_range <- max(z_mat, na.rm = TRUE) - min(z_mat, na.rm = TRUE)
      z_offset   <- max(0.5, elev_range * 0.015)
      
      v_rows <- sapply(pts, `[[`, "row")
      v_cols <- sapply(pts, `[[`, "col")
      
      if (length(pts) >= 3) {
        v_rows_plot <- c(v_rows, v_rows[1])
        v_cols_plot <- c(v_cols, v_cols[1])
      } else {
        v_rows_plot <- v_rows
        v_cols_plot <- v_cols
      }
      
      x_coords <- as.list(v_cols_plot - 1)
      y_coords <- as.list(v_rows_plot - 1)
      z_coords <- as.list(z_mat[cbind(v_rows_plot, v_cols_plot)] + z_offset)
      
      plotlyProxyInvoke(
        proxy,
        "restyle",
        list(
          x = list(x_coords),
          y = list(y_coords),
          z = list(z_coords)
        ),
        list(1L)
      )
    }
  }
  
  # Synchronize Numeric & Slider Inputs for Set-Elevation Brush
  observeEvent(input$brush_elev_slider, {
    if (!isTRUE(all.equal(input$brush_elev_num, input$brush_elev_slider))) {
      updateNumericInput(session, "brush_elev_num", value = input$brush_elev_slider)
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$brush_elev_num, {
    req(!is.na(input$brush_elev_num))
    if (!isTRUE(all.equal(input$brush_elev_num, input$brush_elev_slider))) {
      updateSliderInput(session, "brush_elev_slider", value = input$brush_elev_num)
    }
  }, ignoreInit = TRUE)
  
  # Synchronize Numeric & Slider Inputs for Polygon Target Elevation
  observeEvent(input$poly_elev_slider, {
    if (!isTRUE(all.equal(input$poly_elev_num, input$poly_elev_slider))) {
      updateNumericInput(session, "poly_elev_num", value = input$poly_elev_slider)
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$poly_elev_num, {
    req(!is.na(input$poly_elev_num))
    if (!isTRUE(all.equal(input$poly_elev_num, input$poly_elev_slider))) {
      updateSliderInput(session, "poly_elev_slider", value = input$poly_elev_num)
    }
  }, ignoreInit = TRUE)
  
  # Explicit Camera Reset Button
  observeEvent(input$reset_camera_btn, {
    init_trigger(init_trigger() + 1)
  })
  
  # Undo Last Sculpting Edit (In-Place)
  observeEvent(input$undo_edit_btn, {
    stack <- undo_stack()
    req(length(stack) > 0)
    prev_mat <- stack[[length(stack)]]
    undo_stack(stack[-length(stack)])
    
    terrain_data(prev_mat)
    poly_pts(list())
    poly_snapshot(NULL)
    line_start_pt(NULL)
    update_3d_surface_inplace(prev_mat, list())
  })
  
  # Global Auto-Despike Button
  observeEvent(input$global_despike_btn, {
    z_mat <- terrain_data()
    push_undo_state(z_mat)
    
    n_rows <- nrow(z_mat)
    n_cols <- ncol(z_mat)
    z_new  <- z_mat
    thresh <- input$despike_thresh
    
    for (i in 2:(n_rows - 1)) {
      for (j in 2:(n_cols - 1)) {
        win <- as.vector(z_mat[(i - 1):(i + 1), (j - 1):(j + 1)])
        med_val <- median(win, na.rm = TRUE)
        mad_val <- mad(win, center = med_val, na.rm = TRUE)
        tol     <- max(0.25, thresh * mad_val)
        if (abs(z_mat[i, j] - med_val) > tol) {
          z_new[i, j] <- med_val
        }
      }
    }
    terrain_data(z_new)
    update_3d_surface_inplace(z_new, list())
  })
  
  # File Upload Handler (with Optional Focal NA Void Repair)
  observeEvent(list(input$terrain_file, input$max_dim, input$interp_na_on_load), {
    req(input$terrain_file)
    file_path <- input$terrain_file$datapath
    file_ext  <- tolower(tools::file_ext(input$terrain_file$name))
    
    if (file_ext %in% c("tif", "tiff")) {
      r_orig <- tryCatch(terra::rast(file_path)[[1]] * 1, error = function(e) NULL)
      validate(need(!is.null(r_orig), "Invalid GeoTIFF file."))
      
      orig_raster_full(r_orig)
      
      r_work   <- r_orig
      max_side <- max(nrow(r_work), ncol(r_work))
      if (max_side > input$max_dim) {
        agg_factor <- ceiling(max_side / input$max_dim)
        r_work <- terra::aggregate(r_work, fact = agg_factor, fun = "mean", na.rm = TRUE)
      }
      
      # Store the raw (un-repaired) matrix as base_data so any auto-repaired NAs or spikes
      # register as a large delta (> threshold) and overwrite defects on export
      raw_mat <- as.matrix(r_work, wide = TRUE)
      mat     <- raw_mat
      na_cnt  <- sum(is.na(mat))
      na_cell_count(na_cnt)
      
      if (na_cnt > 0) {
        if (isTRUE(input$interp_na_on_load)) {
          r_fill <- r_work
          pass <- 0
          while (any(is.na(terra::values(r_fill))) && pass < 8) {
            r_fill <- terra::focal(r_fill, w = 5, fun = mean, na.policy = "only", na.rm = TRUE)
            pass <- pass + 1
          }
          mat <- as.matrix(r_fill, wide = TRUE)
        }
        if (any(is.na(mat))) {
          min_val <- min(mat, na.rm = TRUE)
          if (is.infinite(min_val)) min_val <- 0
          mat[is.na(mat)] <- min_val
        }
      }
      
      # Ensure base_data has no NAs for delta subtraction, but flag formerly-NA cells
      if (any(is.na(raw_mat))) {
        raw_mat[is.na(raw_mat)] <- -1e9 # Guarantees |mat - raw_mat| > threshold on formerly NA cells
      }
      
      raster_template(r_work)
      terrain_data(mat)
      base_data(raw_mat)
      
    } else if (file_ext == "csv") {
      loaded_mat <- as.matrix(read.csv(file_path, header = FALSE))
      if (is.numeric(loaded_mat)) {
        na_cell_count(sum(is.na(loaded_mat)))
        if (any(is.na(loaded_mat))) {
          loaded_mat[is.na(loaded_mat)] <- mean(loaded_mat, na.rm = TRUE)
        }
        orig_raster_full(NULL)
        raster_template(NULL)
        terrain_data(loaded_mat)
        base_data(loaded_mat)
      }
    }
    
    # Update elevation slider bounds & smart default Delta Threshold (2% of vertical span)
    mat_curr <- terrain_data()
    min_z <- floor(min(mat_curr, na.rm = TRUE))
    max_z <- ceiling(max(mat_curr, na.rm = TRUE))
    span  <- max(10, max_z - min_z)
    mid_z <- round(mean(mat_curr, na.rm = TRUE), 1)
    
    slider_min <- round(min_z - 0.25 * span)
    slider_max <- round(max_z + 0.25 * span)
    
    updateSliderInput(session, "poly_elev_slider", min = slider_min, max = slider_max, value = mid_z)
    updateNumericInput(session, "poly_elev_num", value = mid_z)
    
    updateSliderInput(session, "brush_elev_slider", min = slider_min, max = slider_max, value = mid_z)
    updateNumericInput(session, "brush_elev_num", value = mid_z)
    
    updateNumericInput(session, "export_delta_thresh", value = round(max(0.5, span * 0.02), 2))
    
    undo_stack(list())
    poly_pts(list())
    poly_snapshot(NULL)
    line_start_pt(NULL)
    init_trigger(init_trigger() + 1)
  }, ignoreInit = TRUE)
  
  # Undo Last Polygon Vertex
  observeEvent(input$undo_vertex, {
    pts <- poly_pts()
    req(length(pts) > 0)
    new_pts <- pts[-length(pts)]
    poly_pts(new_pts)
    
    snap <- poly_snapshot()
    req(snap)
    if (length(new_pts) >= 3) {
      updated_mat <- apply_polygon_elevation(snap, new_pts, input$poly_elev_slider, input$poly_edge_smooth)
      terrain_data(updated_mat)
      update_3d_surface_inplace(updated_mat, new_pts)
    } else {
      terrain_data(snap)
      update_3d_surface_inplace(snap, new_pts)
    }
  })
  
  # Cancel / Clear Active Polygon
  observeEvent(input$clear_poly, {
    snap <- poly_snapshot()
    if (!is.null(snap)) {
      terrain_data(snap)
      update_3d_surface_inplace(snap, list())
    } else {
      update_3d_surface_inplace(terrain_data(), list())
    }
    poly_pts(list())
    poly_snapshot(NULL)
  })
  
  # Commit Polygon Pad
  observeEvent(input$commit_poly, {
    snap <- poly_snapshot()
    if (!is.null(snap)) {
      push_undo_state(snap)
    }
    poly_pts(list())
    poly_snapshot(NULL)
    update_3d_surface_inplace(terrain_data(), list())
  })
  
  # Cancel Two-Point Linear Grade Start Point
  observeEvent(input$cancel_line_btn, {
    line_start_pt(NULL)
    update_3d_surface_inplace(terrain_data(), list())
  })
  
  # Clear temporary markers when deactivating tool or switching modes
  observeEvent(list(input$tool_active, input$tool_mode), {
    poly_pts(list())
    poly_snapshot(NULL)
    line_start_pt(NULL)
    update_3d_surface_inplace(terrain_data(), list())
  }, ignoreInit = TRUE)
  
  # Reset All Terrain Edits (In-place)
  observeEvent(input$reset_btn, {
    push_undo_state(terrain_data())
    base_mat <- base_data()
    # Restore any sentinel -1e9 values if NAs existed
    if (any(base_mat <= -1e8)) {
      valid_min <- min(base_mat[base_mat > -1e8], na.rm = TRUE)
      base_mat[base_mat <= -1e8] <- valid_min
    }
    terrain_data(base_mat)
    poly_pts(list())
    poly_snapshot(NULL)
    line_start_pt(NULL)
    update_3d_surface_inplace(base_mat, list())
  })
  
  # Raster Metadata & Cut/Fill Volumetric Tracker Display
  output$raster_info <- renderUI({
    r_orig   <- orig_raster_full()
    r_work   <- raster_template()
    mat_curr <- terrain_data()
    mat_base <- base_data()
    
    # Exclude sentinel NA cells (-1e9) from Cut/Fill display
    valid_mask <- mat_base > -1e8
    diff_mat   <- mat_curr[valid_mask] - mat_base[valid_mask]
    fill_vol   <- round(sum(diff_mat[diff_mat > 0], na.rm = TRUE), 1)
    cut_vol    <- round(abs(sum(diff_mat[diff_mat < 0], na.rm = TRUE)), 1)
    
    if (!is.null(r_orig) && !is.null(r_work)) {
      crs_name <- ifelse(terra::crs(r_orig) == "", "Unprojected / Local", terra::crs(r_orig, describe = TRUE)$name)
      orig_res <- round(terra::res(r_orig), 4)
      div(
        style = "font-size: 0.85em; color: #2b542c; background: #e8f5e9; padding: 8px; border-radius: 4px;",
        strong("🗺️ GeoTIFF Active:"), br(),
        paste0("Native Grid: ", nrow(r_orig), " x ", ncol(r_orig), " (", orig_res[1], "x", orig_res[2], ")"), br(),
        paste0("3D Working Grid: ", nrow(mat_curr), " x ", ncol(mat_curr), " cells"), br(),
        paste0("NA Voids Repaired: ", na_cell_count(), " cells"), br(),
        paste0("CRS: ", crs_name), br(),
        strong(paste0("📊 Fill: +", fill_vol, " | Cut: -", cut_vol, " | Undo Steps: ", length(undo_stack())))
      )
    } else {
      div(
        style = "font-size: 0.85em; color: #333; background: #f1f3f5; padding: 8px; border-radius: 4px;",
        paste0("Grid: ", nrow(mat_curr), " x ", ncol(mat_curr), " cells (Local Matrix)"), br(),
        strong(paste0("📊 Fill: +", fill_vol, " | Cut: -", cut_vol, " | Undo Steps: ", length(undo_stack())))
      )
    }
  })
  
  # Polygon Status UI
  output$poly_status <- renderUI({
    pts <- poly_pts()
    n_p <- length(pts)
    if (n_p == 0) {
      p(style = "color: #6c757d; font-size: 0.9em;",
        "ℹ️ Click 3 or more points on the 3D surface to define a polygon pad.")
    } else if (n_p < 3) {
      p(style = "color: #d9534f; font-weight: bold; font-size: 0.9em;",
        paste0("🔴 ", n_p, " vertex(es) placed. Click ", 3 - n_p, " more to form a polygon."))
    } else {
      p(style = "color: #2b542c; font-weight: bold; font-size: 0.9em;",
        paste0("✅ Polygon Active (", n_p, " vertices) @ Elev = ", input$poly_elev_slider, "."))
    }
  })
  
  # Two-Point Linear Grade Status UI
  output$line_status <- renderUI({
    pt1 <- line_start_pt()
    if (is.null(pt1)) {
      p(style = "color: #6c757d; font-size: 0.9em;",
        "ℹ️ Step 1: Click the START point of the ramp/channel on the 3D terrain.")
    } else {
      z1 <- round(terrain_data()[pt1$row, pt1$col], 2)
      p(style = "color: #6f42c1; font-weight: bold; font-size: 0.9em;",
        paste0("🔴 Start Locked at (", pt1$row, ", ", pt1$col, ") Elev = ", z1, ". Step 2: Click END point to grade slope."))
    }
  })
  
  # Top Mode Banner
  output$mode_banner <- renderUI({
    if (input$tool_active) {
      width_desc <- if (input$brush_radius == 0) "Single Individual Cell (1x1)" else paste0("Radius = ", input$brush_radius, " cells")
      mode_text  <- switch(
        input$tool_mode,
        "set_elev"     = paste0("⚠️ SCULPT ACTIVE [Set Cell Elevation | ", width_desc, "]: Click terrain to set Z = ", input$brush_elev_num, "."),
        "poly_flat"    = "⚠️ SCULPT ACTIVE [Polygon Constant Elevation]: Click terrain to place vertices.",
        "idw_patch"    = paste0("🩹 DEFECT REPAIR [IDW Void Patch | ", width_desc, "]: Click corrupted/void area to interpolate from clean boundary."),
        "despike"      = paste0("⚡ DEFECT REPAIR [Outlier Despiker | ", width_desc, "]: Click spikes/pits to filter to local median."),
        "linear_grade" = paste0("📏 LINEAR GRADE [Width: ", width_desc, "]: Click Start Point then End Point to carve uniform slope."),
        paste0("⚠️ SCULPT ACTIVE [", toupper(input$tool_mode), " | ", width_desc, "]: Click terrain to modify.")
      )
      div(
        style = "background-color: #d9534f; color: white; padding: 8px 12px; border-radius: 4px; margin-bottom: 8px; font-weight: bold;",
        paste0(mode_text, " (Camera 100% Locked)")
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
      # Trace 1: 3D Red Sphere Marker / Polygon Boundary / Channel Line
      add_trace(
        x = numeric(0),
        y = numeric(0),
        z = numeric(0),
        type = "scatter3d",
        mode = "lines+markers",
        line = list(color = "#ffd700", width = 6),
        marker = list(
          size = 8,
          color = "#ff0000",
          symbol = "circle",
          opacity = 1.0,
          line = list(color = "#ffffff", width = 1.5)
        ),
        name = "Selection",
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
    
    # Ignore clicks that land directly on Trace 1 (red spheres/lines)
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
    
    # -------------------------------------------------------------------------
    # Branch 1: Polygon Constant Elevation Mode
    # -------------------------------------------------------------------------
    if (input$tool_mode == "poly_flat") {
      pts <- poly_pts()
      
      if (length(pts) == 0) {
        poly_snapshot(z_mat)
        clicked_z <- round(z_mat[row_center, col_center], 1)
        updateSliderInput(session, "poly_elev_slider", value = clicked_z)
        updateNumericInput(session, "poly_elev_num", value = clicked_z)
      }
      
      new_pts <- append(pts, list(list(row = row_center, col = col_center)))
      poly_pts(new_pts)
      
      snap <- poly_snapshot()
      if (length(new_pts) >= 3) {
        target_z    <- if (length(pts) == 0) round(z_mat[row_center, col_center], 1) else input$poly_elev_slider
        updated_mat <- apply_polygon_elevation(snap, new_pts, target_z, input$poly_edge_smooth)
        terrain_data(updated_mat)
        update_3d_surface_inplace(updated_mat, new_pts)
      } else {
        update_3d_surface_inplace(snap, new_pts)
      }
      return()
    }
    
    # -------------------------------------------------------------------------
    # Branch 2: Set Cell Elevation (Point-and-Click Brush, supports r = 0 single cell)
    # -------------------------------------------------------------------------
    if (input$tool_mode == "set_elev") {
      if (isTRUE(input$sample_elev_mode)) {
        sampled_z <- round(z_mat[row_center, col_center], 2)
        updateNumericInput(session, "brush_elev_num", value = sampled_z)
        updateSliderInput(session, "brush_elev_slider", value = sampled_z)
        updateCheckboxInput(session, "sample_elev_mode", value = FALSE)
        update_3d_surface_inplace(z_mat, list(list(row = row_center, col = col_center)))
        return()
      }
      
      push_undo_state(z_mat)
      r        <- input$brush_radius
      target_z <- input$brush_elev_num
      z_new    <- z_mat
      
      if (r == 0) {
        z_new[row_center, col_center] <- target_z
      } else {
        r_min <- max(1, row_center - r)
        r_max <- min(n_rows, row_center + r)
        c_min <- max(1, col_center - r)
        c_max <- min(n_cols, col_center + r)
        
        for (i in r_min:r_max) {
          for (j in c_min:c_max) {
            dist <- sqrt((i - row_center)^2 + (j - col_center)^2)
            if (dist <= r) {
              if (isTRUE(input$feather_set_elev)) {
                weight <- exp(-(dist^2) / (2 * (r / 2)^2))
                z_new[i, j] <- (1 - weight) * z_mat[i, j] + (weight * target_z)
              } else {
                z_new[i, j] <- target_z
              }
            }
          }
        }
      }
      
      terrain_data(z_new)
      update_3d_surface_inplace(z_new, list(list(row = row_center, col = col_center)))
      return()
    }
    
    # -------------------------------------------------------------------------
    # Branch 3: Void / Missing-Data Patch (IDW Interpolation from Surrounding Ring)
    # -------------------------------------------------------------------------
    if (input$tool_mode == "idw_patch") {
      push_undo_state(z_mat)
      r     <- max(1, input$brush_radius)
      pwr   <- input$idw_power
      z_new <- z_mat
      
      ring_outer <- r + 2
      r_min <- max(1, row_center - ring_outer)
      r_max <- min(n_rows, row_center + ring_outer)
      c_min <- max(1, col_center - ring_outer)
      c_max <- min(n_cols, col_center + ring_outer)
      
      bnd_rows <- integer(0)
      bnd_cols <- integer(0)
      bnd_vals <- numeric(0)
      
      for (i in r_min:r_max) {
        for (j in c_min:c_max) {
          d <- sqrt((i - row_center)^2 + (j - col_center)^2)
          if (d > r && d <= ring_outer + 0.5 && !is.na(z_mat[i, j])) {
            bnd_rows <- c(bnd_rows, i)
            bnd_cols <- c(bnd_cols, j)
            bnd_vals <- c(bnd_vals, z_mat[i, j])
          }
        }
      }
      
      if (length(bnd_vals) > 0) {
        for (i in max(1, row_center - r):min(n_rows, row_center + r)) {
          for (j in max(1, col_center - r):min(n_cols, col_center + r)) {
            d_center <- sqrt((i - row_center)^2 + (j - col_center)^2)
            if (d_center <= r) {
              dists   <- sqrt((i - bnd_rows)^2 + (j - bnd_cols)^2)
              weights <- 1 / (dists^pwr + 1e-6)
              z_new[i, j] <- sum(weights * bnd_vals) / sum(weights)
            }
          }
        }
      }
      
      terrain_data(z_new)
      update_3d_surface_inplace(z_new, list(list(row = row_center, col = col_center)))
      return()
    }
    
    # -------------------------------------------------------------------------
    # Branch 4: Spike & Outlier Despiker (Local Median / MAD Filter)
    # -------------------------------------------------------------------------
    if (input$tool_mode == "despike") {
      push_undo_state(z_mat)
      r      <- input$brush_radius
      thresh <- input$despike_thresh
      z_new  <- z_mat
      
      r_min <- max(1, row_center - r)
      r_max <- min(n_rows, row_center + r)
      c_min <- max(1, col_center - r)
      c_max <- min(n_cols, col_center + r)
      
      for (i in r_min:r_max) {
        for (j in c_min:c_max) {
          dist <- sqrt((i - row_center)^2 + (j - col_center)^2)
          if (dist <= r) {
            nb_r <- max(1, i - 2):min(n_rows, i + 2)
            nb_c <- max(1, j - 2):min(n_cols, j + 2)
            win  <- as.vector(z_mat[nb_r, nb_c])
            med_val <- median(win, na.rm = TRUE)
            mad_val <- mad(win, center = med_val, na.rm = TRUE)
            tol     <- if (r == 0) 0 else max(0.2, thresh * mad_val)
            
            if (abs(z_mat[i, j] - med_val) >= tol) {
              z_new[i, j] <- med_val
            }
          }
        }
      }
      
      terrain_data(z_new)
      update_3d_surface_inplace(z_new, list(list(row = row_center, col = col_center)))
      return()
    }
    
    # -------------------------------------------------------------------------
    # Branch 5: Two-Point Linear Grade / Culvert Trench
    # -------------------------------------------------------------------------
    if (input$tool_mode == "linear_grade") {
      pt1 <- line_start_pt()
      if (is.null(pt1)) {
        pt_start <- list(row = row_center, col = col_center)
        line_start_pt(pt_start)
        update_3d_surface_inplace(z_mat, list(pt_start))
      } else {
        push_undo_state(z_mat)
        pt_end <- list(row = row_center, col = col_center)
        z_new  <- apply_two_point_grade(
          z_mat        = z_mat,
          pt1          = pt1,
          pt2          = pt_end,
          r            = input$brush_radius,
          smooth_banks = isTRUE(input$feather_line_banks)
        )
        line_start_pt(NULL)
        terrain_data(z_new)
        update_3d_surface_inplace(z_new, list(pt1, pt_end))
      }
      return()
    }
    
    # -------------------------------------------------------------------------
    # Branch 6: Direct Brush Modes (Raise, Lower, Smooth; supports r = 0 single cell)
    # -------------------------------------------------------------------------
    push_undo_state(z_mat)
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
          weight <- if (r == 0) 1.0 else exp(-(dist^2) / (2 * (r / 2)^2))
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
    update_3d_surface_inplace(z_new, list())
  })
  
  # Live Polygon Elevation & Edge Smoothing Updates
  observeEvent(list(input$poly_elev_slider, input$poly_edge_smooth), {
    req(input$tool_mode == "poly_flat")
    pts  <- poly_pts()
    snap <- poly_snapshot()
    req(length(pts) >= 3, !is.null(snap))
    
    updated_mat <- apply_polygon_elevation(
      base_mat      = snap,
      pts           = pts,
      target_z      = input$poly_elev_slider,
      smooth_passes = input$poly_edge_smooth
    )
    
    terrain_data(updated_mat)
    update_3d_surface_inplace(updated_mat, pts)
  }, ignoreInit = TRUE)
  
  # Export Georeferenced GeoTIFF Resampled to Original Native Resolution
  # Uses Threshold-Gated Overlay:
  #   - If |Delta Z| <= export_delta_thresh: Overlays Delta Z onto r_orig (preserves native detail)
  #   - If |Delta Z| >  export_delta_thresh (or r_orig is NA): Uses resampled sculpted surface directly
  output$download_tif <- downloadHandler(
    filename = function() {
      paste0("sculpted_terrain_native_res_", Sys.Date(), ".tif")
    },
    content = function(file) {
      withProgress(message = "Resampling to native GeoTIFF resolution...", value = 0.2, {
        mat_curr <- terrain_data()
        mat_base <- base_data()
        r_work   <- raster_template()
        r_orig   <- orig_raster_full()
        thresh   <- ifelse(is.na(input$export_delta_thresh), 1.0, max(0, input$export_delta_thresh))
        
        if (!is.null(r_orig) && !is.null(r_work)) {
          # Build working-grid rasters for: (1) Sculpted Surface and (2) Elevation Delta
          r_sculpt_work <- r_work
          terra::values(r_sculpt_work) <- as.vector(t(mat_curr))
          
          delta_mat <- mat_curr - mat_base
          r_delta_work <- r_work
          terra::values(r_delta_work) <- as.vector(t(delta_mat))
          
          if (nrow(r_orig) == nrow(r_work) && ncol(r_orig) == ncol(r_work)) {
            r_sculpt_native <- r_sculpt_work
            r_delta_native  <- r_delta_work
          } else {
            incProgress(0.4, detail = "Resampling sculpted surface & delta to native resolution...")
            r_sculpt_native <- terra::resample(r_sculpt_work, r_orig, method = "bilinear")
            r_delta_native  <- terra::resample(r_delta_work,  r_orig, method = "bilinear")
          }
          
          incProgress(0.25, detail = "Applying threshold gate to prevent defect bleed-through...")
          orig_vals   <- terra::values(r_orig)
          sculpt_vals <- terra::values(r_sculpt_native)
          delta_vals  <- terra::values(r_delta_native)
          delta_vals[is.na(delta_vals)] <- 0
          
          # Identify cells that changed by more than threshold OR were originally NA/corrupted
          replace_mask <- (abs(delta_vals) > thresh) | is.na(orig_vals)
          
          # Initialize output with delta overlay (for unchanged / lightly feathered cells <= thresh)
          out_vals <- orig_vals + delta_vals
          
          # Overwrite heavily modified / repaired cells directly with the clean sculpted surface
          out_vals[replace_mask] <- sculpt_vals[replace_mask]
          
          r_out <- r_orig
          terra::values(r_out) <- out_vals
        } else {
          r_out <- terra::rast(mat_curr)
        }
        
        incProgress(0.15, detail = "Writing GeoTIFF to disk...")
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
