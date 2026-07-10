# server ----

server <- function(input, output, session) {
  
  # settings io ----
  numeric_setting_names <- c(
    "star_mass_sol",
    "planet_a_au",
    "planet_mass_earth",
    "moon_a_km",
    "moon_mass_moon",
    "moon_e",
    "moon_i_deg",
    "moon_phase_deg",
    "moon_peri_deg",
    "observer_lat_deg",
    "frame_day"
  );

  setting_names <- c(
    numeric_setting_names,
    "observer_terminator_deg"
  );

  output$download_settings <- downloadHandler(
    filename = function() {
      paste0(
        "terminator_eclipse_settings_",
        format(Sys.time(), "%Y%m%d_%H%M%S"),
        ".json"
      );
    },
    content = function(file) {
      settings <- lapply(setting_names, function(setting_name) {
        input[[setting_name]]
      });

      names(settings) <- setting_names;
      settings$settings_version <- 1;

      writeLines(
        jsonlite::toJSON(
          settings,
          auto_unbox = TRUE,
          pretty = TRUE
        ),
        file
      );
    }
  );

  observeEvent(input$settings_file, {
    tryCatch(
      {
        settings <- jsonlite::fromJSON(
          input$settings_file$datapath,
          simplifyVector = TRUE
        );

        for (setting_name in numeric_setting_names) {
          if (!is.null(settings[[setting_name]])) {
            updateSliderInput(
              session,
              setting_name,
              value = as.numeric(settings[[setting_name]])
            );
          }
        }

        if (!is.null(settings$observer_terminator_deg)) {
          updateRadioButtons(
            session,
            "observer_terminator_deg",
            selected = as.character(settings$observer_terminator_deg)
          );
        }

        showNotification(
          "Imported settings. Click Update to rerun the simulation.",
          type = "message"
        );
      },
      error = function(e) {
        showNotification(
          paste("Could not import settings:", e$message),
          type = "error"
        );
      }
    );
  }, ignoreInit = TRUE);

  # model ----
  # Recompute the physical simulation only when the user clicks Update.
  model <- eventReactive(
    input$update,
    {
      # User controls mass and orbital distance; radii and luminosity are
      # derived so the parameter space stays physically constrained.
      star_mass_m <- input$star_mass_sol * mass_sun;
      star_radius_m <- input$star_mass_sol * solar_radius_m;
      
      # Approximate mass-luminosity relation for low-mass main-sequence stars.
      star_lum_sol <- ifelse(
        input$star_mass_sol < 0.43,
        0.23 * input$star_mass_sol^2.3,
        input$star_mass_sol^4
      );
      
      planet_a_m <- input$planet_a_au * au_m;
      planet_mass_m <- input$planet_mass_earth * mass_earth;
      planet_radius_m <- earth_radius_m * input$planet_mass_earth^0.27;
      planet_radius_earth <- planet_radius_m / earth_radius_m;
      surface_g <- input$planet_mass_earth / planet_radius_earth^2;
      
      moon_a_m <- input$moon_a_km * 1000;
      moon_mass_m <- input$moon_mass_moon * mass_moon;
      moon_radius_m <- moon_radius_m0 * input$moon_mass_moon^(1 / 3);
      
      earth_flux <- star_lum_sol / input$planet_a_au^2;
      hz_center_au <- sqrt(star_lum_sol);
      hill_m <- planet_a_m * (planet_mass_m / (3 * star_mass_m))^(1 / 3);
      
      # These checks flag implausible or misleading slider combinations.
      warnings <- character(0);
      
      if (surface_g < 0.7 | surface_g > 1.6) {
        warnings <- c(
          warnings,
          paste0(
            "Surface gravity is outside the rough comfortable band: ",
            round(surface_g, 2),
            " g."
          )
        );
      }
      
      if (moon_a_m > 0.4 * hill_m) {
        warnings <- c(
          warnings,
          "Moon orbit is beyond 0.4 Hill radii and may be unstable."
        );
      }
      
      if (moon_a_m < 3 * planet_radius_m) {
        warnings <- c(
          warnings,
          "Moon orbit is very close to the planet."
        );
      }
      
      if (earth_flux < 0.35 | earth_flux > 1.5) {
        warnings <- c(
          warnings,
          paste0(
            "Incident flux is outside the rough HZ band: ",
            round(earth_flux, 2),
            " Earth flux."
          )
        );
      }
      
      # initial orbital state ----
      # The star is fixed. The planet starts on a circular orbit around it.
      planet_v <- sqrt(gravitational_constant * star_mass_m / planet_a_m);
      planet_year_days <- 2 * pi * sqrt(
        planet_a_m^3 / (gravitational_constant * star_mass_m)
      ) / seconds_per_day;
      
      moon_e <- input$moon_e;
      moon_p_m <- moon_a_m * (1 - moon_e^2);
      incl_rad <- input$moon_i_deg * pi / 180;
      phase_rad <- input$moon_phase_deg * pi / 180;
      peri_rad <- input$moon_peri_deg * pi / 180;
      true_anom_rad <- phase_rad - peri_rad;
      
      # Convert the moon's Kepler-style controls into position and velocity
      # vectors for orbitr. e1 points toward the star from the planet.
      moon_r_m <- moon_p_m / (1 + moon_e * cos(true_anom_rad));
      moon_mu <- gravitational_constant * (planet_mass_m + moon_mass_m);
      moon_speed_scale <- sqrt(moon_mu / moon_p_m);
      
      e1 <- c(-1, 0, 0);
      e2 <- c(0, cos(incl_rad), sin(incl_rad));
      
      # Periapsis rotates the ellipse within the chosen orbital plane.
      p_hat <- cos(peri_rad) * e1 + sin(peri_rad) * e2;
      q_hat <- -sin(peri_rad) * e1 + cos(peri_rad) * e2;
      
      rel_pos <- moon_r_m * (
        cos(true_anom_rad) * p_hat + sin(true_anom_rad) * q_hat
      );
      
      rel_vel <- moon_speed_scale * (
        -sin(true_anom_rad) * p_hat +
          (moon_e + cos(true_anom_rad)) * q_hat
      );
      
      # orbitr integration ----
      # orbitr handles the changing 3D locations. The sky projection below is
      # separate because it depends on a chosen surface observer.
      sim <- create_system() %>%
        add_body(
          "Sun",
          mass = star_mass_m
        ) %>%
        add_body(
          "Planet",
          mass = planet_mass_m,
          x = planet_a_m,
          vy = planet_v
        ) %>%
        add_body(
          "Moon",
          mass = moon_mass_m,
          x = planet_a_m + rel_pos[1],
          y = rel_pos[2],
          z = rel_pos[3],
          vx = rel_vel[1],
          vy = planet_v + rel_vel[2],
          vz = rel_vel[3]
        ) %>%
        simulate_system(
          time_step = seconds_per_hour ,
          duration = seconds_per_day * (
            search_duration_days + display_duration_days
          )
        );
      
      # Planet-centered body positions for long-horizon eclipse search.
      body_long <- sim %>%
        shift_reference_frame("Planet", keep_center = FALSE) %>%
        filter(id %in% c("Sun", "Moon")) %>%
        mutate(
          day = time / seconds_per_day,
          frame_day = round(day, 4)
        );
      
      # Wide form is the minimal table needed for eclipse search: one row per
      # simulated hour with star and moon vectors from the planet center.
      body_wide <- body_long %>%
        group_by(time) %>%
        summarize(
          day = first(day),
          frame_day = first(frame_day),
          sx = x[id == "Sun"],
          sy = y[id == "Sun"],
          sz = z[id == "Sun"],
          mx = x[id == "Moon"],
          my = y[id == "Moon"],
          mz = z[id == "Moon"],
          .groups = "drop"
        );
      
      # display window ----
      # Search with only central-shadow coordinates. Plot-heavy columns are
      # delayed until after the display window is known.
      frame_days <- body_wide %>%
        distinct(frame_day) %>%
        arrange(frame_day) %>%
        pull(frame_day);
      
      frame_dt <- median(diff(frame_days));
      
      eclipse_focus_day <- NA_real_;
      
      eclipse_events <- body_wide %>%
        filter(frame_day <= search_duration_days) %>%
        mutate(
          sr = sqrt(sx^2 + sy^2 + sz^2),
          sux = sx / sr,
          suy = sy / sr,
          suz = sz / sr,
          north_x0 = -suz * sux,
          north_y0 = -suz * suy,
          north_z0 = 1 - suz^2,
          north_r = sqrt(north_x0^2 + north_y0^2 + north_z0^2),
          north_x = north_x0 / north_r,
          north_y = north_y0 / north_r,
          north_z = north_z0 / north_r,
          east_x = north_y * suz - north_z * suy,
          east_y = north_z * sux - north_x * suz,
          east_z = north_x * suy - north_y * sux,
          dx = mx - sx,
          dy = my - sy,
          dz = mz - sz,
          aa = dx^2 + dy^2 + dz^2,
          bb = 2 * (sx * dx + sy * dy + sz * dz),
          cc = sx^2 + sy^2 + sz^2 - planet_radius_m^2,
          disc = bb^2 - 4 * aa * cc,
          root = sqrt(pmax(disc, 0)),
          t1 = (-bb - root) / (2 * aa),
          t2 = (-bb + root) / (2 * aa),
          t_hit = case_when(
            disc < 0 ~ NA_real_,
            t1 > 1 & t2 > 1 ~ pmin(t1, t2),
            t1 > 1 ~ t1,
            t2 > 1 ~ t2,
            TRUE ~ NA_real_
          ),
          ecl_hx = sx + t_hit * dx,
          ecl_hy = sy + t_hit * dy,
          ecl_hz = sz + t_hit * dz,
          ecl_dot_s = ecl_hx * sux + ecl_hy * suy + ecl_hz * suz,
          ecl_dot_e = ecl_hx * east_x + ecl_hy * east_y +
            ecl_hz * east_z,
          ecl_dot_n = ecl_hx * north_x + ecl_hy * north_y +
            ecl_hz * north_z,
          lon_deg = atan2(ecl_dot_e, ecl_dot_s) * 180 / pi,
          lat_deg = asin(
            pmax(-1, pmin(1, ecl_dot_n / planet_radius_m))
          ) * 180 / pi
        ) %>%
        filter(!is.na(lon_deg)) %>%
        transmute(
          frame_day = frame_day,
          lon_deg = lon_deg,
          lat_deg = lat_deg
        ) %>%
        arrange(frame_day);
      
      if (nrow(eclipse_events) > 0) {
        eclipse_events <- eclipse_events %>%
          mutate(
            lon_gap = abs(
              lon_deg - lag(lon_deg, default = first(lon_deg))
            ),
            day_gap = frame_day - lag(
              frame_day,
              default = first(frame_day)
            ),
            event = cumsum(
              lon_gap > 180 | day_gap > max(0.15, 2.5 * frame_dt)
            )
          );
        
        eclipse_focus <- eclipse_events %>%
          group_by(event) %>%
          summarize(
            start_day = min(frame_day),
            closest_terminator_day = frame_day[
              which.min(abs(abs(lon_deg) - 90))
            ],
            min_terminator_gap_deg = min(abs(abs(lon_deg) - 90)),
            .groups = "drop"
          ) %>%
          filter(min_terminator_gap_deg <= terminator_margin_deg) %>%
          arrange(start_day) %>%
          slice_head(n = 1);
        
        if (nrow(eclipse_focus) > 0) {
          eclipse_focus_day <- eclipse_focus$closest_terminator_day[1];
        }
      }
      
      if (is.na(eclipse_focus_day)) {
        warnings <- c(
          warnings,
          paste0(
            "No likely terminator-crossing central eclipse found in ",
            search_duration_days,
            " days."
          )
        );
        
        display_min_day <- 0;
      } else {
        display_min_day <- max(
          min(frame_days),
          eclipse_focus_day - pre_eclipse_days
        );
      }
      
      display_max_day <- min(
        max(frame_days),
        display_min_day + display_duration_days
      );
      
      # Keep only the visible window for plotting projections and observer
      # reprojection. The long horizon has already served the search.
      body_long <- body_long %>%
        filter(
          frame_day >= display_min_day,
          frame_day <= display_max_day
        );
      
      body_wide <- body_wide %>%
        filter(
          frame_day >= display_min_day,
          frame_day <= display_max_day
        );
      
      # map projection ----
      # One row per displayed hour. Moon coordinates are always present.
      # Eclipse coordinates are NA when the shadow centerline misses the planet.
      map_path <- body_wide %>%
        mutate(
          sr = sqrt(sx^2 + sy^2 + sz^2),
          sux = sx / sr,
          suy = sy / sr,
          suz = sz / sr,
          north_x0 = -suz * sux,
          north_y0 = -suz * suy,
          north_z0 = 1 - suz^2,
          north_r = sqrt(north_x0^2 + north_y0^2 + north_z0^2),
          north_x = north_x0 / north_r,
          north_y = north_y0 / north_r,
          north_z = north_z0 / north_r,
          east_x = north_y * suz - north_z * suy,
          east_y = north_z * sux - north_x * suz,
          east_z = north_x * suy - north_y * sux,
          mr = sqrt(mx^2 + my^2 + mz^2),
          moon_hx = planet_radius_m * mx / mr,
          moon_hy = planet_radius_m * my / mr,
          moon_hz = planet_radius_m * mz / mr,
          moon_dot_s = moon_hx * sux + moon_hy * suy + moon_hz * suz,
          moon_dot_e = moon_hx * east_x + moon_hy * east_y +
            moon_hz * east_z,
          moon_dot_n = moon_hx * north_x + moon_hy * north_y +
            moon_hz * north_z,
          moon_lon_deg = atan2(moon_dot_e, moon_dot_s) * 180 / pi,
          moon_lat_deg = asin(
            pmax(-1, pmin(1, moon_dot_n / planet_radius_m))
          ) * 180 / pi,
          dx = mx - sx,
          dy = my - sy,
          dz = mz - sz,
          aa = dx^2 + dy^2 + dz^2,
          bb = 2 * (sx * dx + sy * dy + sz * dz),
          cc = sx^2 + sy^2 + sz^2 - planet_radius_m^2,
          disc = bb^2 - 4 * aa * cc,
          root = sqrt(pmax(disc, 0)),
          t1 = (-bb - root) / (2 * aa),
          t2 = (-bb + root) / (2 * aa),
          t_hit = case_when(
            disc < 0 ~ NA_real_,
            t1 > 1 & t2 > 1 ~ pmin(t1, t2),
            t1 > 1 ~ t1,
            t2 > 1 ~ t2,
            TRUE ~ NA_real_
          ),
          ecl_hx = sx + t_hit * dx,
          ecl_hy = sy + t_hit * dy,
          ecl_hz = sz + t_hit * dz,
          ecl_dot_s = ecl_hx * sux + ecl_hy * suy + ecl_hz * suz,
          ecl_dot_e = ecl_hx * east_x + ecl_hy * east_y +
            ecl_hz * east_z,
          ecl_dot_n = ecl_hx * north_x + ecl_hy * north_y +
            ecl_hz * north_z,
          ecl_lon_deg = atan2(ecl_dot_e, ecl_dot_s) * 180 / pi,
          ecl_lat_deg = asin(
            pmax(-1, pmin(1, ecl_dot_n / planet_radius_m))
          ) * 180 / pi
        );
      
      # Pack all derived products together so plots and diagnostics use the
      # same simulation run.
      list(
        body_long = body_long,
        map_path = map_path,
        planet_radius_m = planet_radius_m,
        star_radius_m = star_radius_m,
        moon_radius_m = moon_radius_m,
        planet_year_days = planet_year_days,
        frame_window = data.frame(
          display_min_day = display_min_day,
          display_max_day = display_max_day,
          eclipse_focus_day = eclipse_focus_day
        ),
        diagnostics = data.frame(
          quantity = c(
            "Star radius, solar",
            "Star luminosity, solar",
            "HZ center, AU",
            "Year length, Earth days",
            "Planet radius, Earth",
            "Surface gravity, g",
            "Incident flux, Earth",
            "Hill radius, km",
            "Moon orbit / Hill radius",
            "Moon radius, Luna"
          ),
          value = round(
            c(
              star_radius_m / solar_radius_m,
              star_lum_sol,
              hz_center_au,
              planet_year_days,
              planet_radius_earth,
              surface_g,
              earth_flux,
              hill_m / 1000,
              moon_a_m / hill_m,
              moon_radius_m / moon_radius_m0
            ),
            3
          )
        ),
        warnings = warnings
      );
    },
    ignoreNULL = FALSE
  );
  
  # viewpoint projection ----
  # Reproject body positions for the chosen terminator observer without
  # rerunning the orbital simulation.
  sky_view <- reactive({
    body_long <- model()$body_long;
    planet_radius_m <- model()$planet_radius_m;
    star_radius_m <- model()$star_radius_m;
    moon_radius_m <- model()$moon_radius_m;
    observer_lat_rad <- input$observer_lat_deg * pi / 180;
    observer_lon_rad <- as.numeric(input$observer_terminator_deg) * pi / 180;

    body_long %>%
      group_by(time) %>%
      mutate(
        sx = x[id == "Sun"],
        sy = y[id == "Sun"],
        sz = z[id == "Sun"],
        sr = sqrt(sx^2 + sy^2 + sz^2),
        sxu = sx / sr,
        syu = sy / sr,
        szu = sz / sr,
        north_x0 = -szu * sxu,
        north_y0 = -szu * syu,
        north_z0 = 1 - szu^2,
        north_r = sqrt(north_x0^2 + north_y0^2 + north_z0^2),
        north_x = north_x0 / north_r,
        north_y = north_y0 / north_r,
        north_z = north_z0 / north_r,
        east_x = north_y * szu - north_z * syu,
        east_y = north_z * sxu - north_x * szu,
        east_z = north_x * syu - north_y * sxu,
        upx = cos(observer_lat_rad) * (
          cos(observer_lon_rad) * sxu + sin(observer_lon_rad) * east_x
        ) + sin(observer_lat_rad) * north_x,
        upy = cos(observer_lat_rad) * (
          cos(observer_lon_rad) * syu + sin(observer_lon_rad) * east_y
        ) + sin(observer_lat_rad) * north_y,
        upz = cos(observer_lat_rad) * (
          cos(observer_lon_rad) * szu + sin(observer_lon_rad) * east_z
        ) + sin(observer_lat_rad) * north_z,
        fx = sxu,
        fy = syu,
        fz = szu,
        rx = fy * upz - fz * upy,
        ry = fz * upx - fx * upz,
        rz = fx * upy - fy * upx,
        ox = planet_radius_m * upx,
        oy = planet_radius_m * upy,
        oz = planet_radius_m * upz,
        vx = x - ox,
        vy = y - oy,
        vz = z - oz,
        vr = sqrt(vx^2 + vy^2 + vz^2),
        vux = vx / vr,
        vuy = vy / vr,
        vuz = vz / vr,
        stx = vux[id == "Sun"],
        sty = vuy[id == "Sun"],
        stz = vuz[id == "Sun"],
        alt_deg = asin(
          pmax(-1, pmin(1, vux * upx + vuy * upy + vuz * upz))
        ) * 180 / pi,
        x_deg = atan2(
          vux * rx + vuy * ry + vuz * rz,
          vux * fx + vuy * fy + vuz * fz
        ) * 180 / pi,
        sep_from_star_deg = acos(
          pmax(-1, pmin(1, vux * stx + vuy * sty + vuz * stz))
        ) * 180 / pi,
        angular_diam_deg = case_when(
          id == "Sun" ~ 2 * asin(star_radius_m / vr) * 180 / pi,
          id == "Moon" ~ 2 * asin(moon_radius_m / vr) * 180 / pi
        ),
        sun_ang_diam_deg = angular_diam_deg[id == "Sun"],
        observer_eclipse = id == "Moon" & sep_from_star_deg <=
          (angular_diam_deg + sun_ang_diam_deg) / 2
      ) %>%
      ungroup();
  });
  
  observeEvent(input$debug, {
    browser();
  }, ignoreInit = TRUE);
  
  # controls ----
  # Reset the animation slider to the selected display window.
  observeEvent(
    model(),
    {
      frame_window <- model()$frame_window;
      
      updateSliderInput(
        session,
        "frame_day",
        min = frame_window$display_min_day,
        max = frame_window$display_max_day,
        value = frame_window$display_min_day,
        step = 1 / 24
      );
    }
  );
  # text outputs ----
  output$warnings <- renderText({
    warnings <- model()$warnings;
    
    if (length(warnings) == 0) {
      return("No warnings.");
    }
    
    paste(warnings, collapse = "\n");
  });
  
  output$diagnostics <- renderTable({
    model()$diagnostics;
  });
  
  # sky plot ----
  output$sky_plot <- renderPlot({
    sky <- sky_view();
    display_min_day <- model()$frame_window$display_min_day;

    frame_now <- sky %>%
      distinct(frame_day) %>%
      mutate(frame_gap = abs(frame_day - input$frame_day)) %>%
      slice_min(frame_gap, n = 1, with_ties = FALSE) %>%
      pull(frame_day);

    planet_year_days <- model()$planet_year_days;
    local_year_len <- round(planet_year_days);
    local_year_day <- floor(frame_now %% planet_year_days) + 1;
    local_year_day <- pmin(local_year_day, local_year_len);
    time_label <- paste0(
      "Earth day ",
      round(frame_now, 2),
      " -- local year day ",
      local_year_day,
      "/",
      local_year_len
    );

    sky_now <- sky %>%
      filter(frame_day == frame_now);

    trail <- sky %>%
      filter(
        id == "Moon",
        frame_day >= display_min_day,
        frame_day <= frame_now
      );

    sun_now <- sky_now %>%
      filter(id == "Sun");

    moon_now <- sky_now %>%
      filter(id == "Moon");

    plot(
      NA,
      NA,
      xlim = c(-sky_x_lim, sky_x_lim),
      ylim = c(-sky_y_lim, sky_y_lim),
      asp = 1,
      xlab = "degrees left/right of star",
      ylab = "degrees above/below horizon",
      main = paste0("Terminator sky, ", time_label)
    );

    rect(
      -sky_x_lim,
      -sky_y_lim,
      sky_x_lim,
      0,
      col = "gray90",
      border = NA
    );

    if (nrow(trail) > 1) {
      lines(trail$x_deg, trail$alt_deg);
    }

    symbols(
      0,
      0,
      circles = sun_now$angular_diam_deg / 2,
      inches = FALSE,
      add = TRUE
    );

    symbols(
      moon_now$x_deg,
      moon_now$alt_deg,
      circles = moon_now$angular_diam_deg / 2,
      inches = FALSE,
      add = TRUE
    );

    box();
  });
  # map plot ----
  output$map_plot <- renderPlot({
    sky <- sky_view();
    map_path <- model()$map_path;
    display_min_day <- model()$frame_window$display_min_day;

    frame_days <- sky %>%
      distinct(frame_day) %>%
      arrange(frame_day) %>%
      pull(frame_day);

    frame_dt <- 0.25;

    if (length(frame_days) > 1) {
      frame_dt <- median(diff(frame_days));
    }

    frame_now <- sky %>%
      distinct(frame_day) %>%
      mutate(frame_gap = abs(frame_day - input$frame_day)) %>%
      slice_min(frame_gap, n = 1, with_ties = FALSE) %>%
      pull(frame_day);

    planet_year_days <- model()$planet_year_days;
    local_year_len <- round(planet_year_days);
    local_year_day <- floor(frame_now %% planet_year_days) + 1;
    local_year_day <- pmin(local_year_day, local_year_len);
    time_label <- paste0(
      "Earth day ",
      round(frame_now, 2),
      " -- local year day ",
      local_year_day,
      "/",
      local_year_len
    );

    map_now <- map_path %>%
      filter(
        frame_day >= display_min_day,
        frame_day <= frame_now
      ) %>%
      arrange(frame_day);

    moon_now <- map_now %>%
      mutate(
        lon_gap = abs(
          moon_lon_deg - lag(
            moon_lon_deg,
            default = first(moon_lon_deg)
          )
        ),
        segment = cumsum(lon_gap > 180)
      );

    eclipse_now <- map_now %>%
      filter(!is.na(ecl_lon_deg)) %>%
      mutate(
        lon_gap = abs(
          ecl_lon_deg - lag(
            ecl_lon_deg,
            default = first(ecl_lon_deg)
          )
        ),
        day_gap = frame_day - lag(
          frame_day,
          default = first(frame_day)
        ),
        segment = cumsum(
          lon_gap > 180 | day_gap > max(0.15, 2.5 * frame_dt)
        )
      );

    observer_lon_deg <- as.numeric(input$observer_terminator_deg);
    observer_lat_deg <- input$observer_lat_deg;

    observer_eclipse_now <- sky %>%
      filter(
        frame_day == frame_now,
        id == "Moon",
        observer_eclipse
      );

    plot(
      NA,
      NA,
      xlim = c(-180, 180),
      ylim = c(-90, 90),
      asp = 1,
      xlab = "star-fixed longitude",
      ylab = "latitude",
      main = paste0("Planet map through ", time_label)
    );

    rect(
      -180,
      -90,
      -90,
      90,
      col = "gray90",
      border = NA
    );

    rect(
      90,
      -90,
      180,
      90,
      col = "gray90",
      border = NA
    );

    abline(v = c(-90, 90), lty = 2);

    if (nrow(moon_now) > 1) {
      for (xx in split(moon_now, moon_now$segment)) {
        if (nrow(xx) > 1) {
          lines(
            xx$moon_lon_deg,
            xx$moon_lat_deg,
            lty = 1,
            lwd = 1.3
          );
        }
      }
    }

    if (nrow(eclipse_now) > 0) {
      for (xx in split(eclipse_now, eclipse_now$segment)) {
        if (nrow(xx) > 1) {
          lines(
            xx$ecl_lon_deg,
            xx$ecl_lat_deg,
            lty = 3,
            lwd = 2,
            col = "red"
          );
        }

        if (nrow(xx) == 1) {
          points(
            xx$ecl_lon_deg,
            xx$ecl_lat_deg,
            pch = 4,
            cex = 1.2
          );
        }
      }
    }

    if (nrow(moon_now) > 0) {
      points(
        tail(moon_now$moon_lon_deg, 1),
        tail(moon_now$moon_lat_deg, 1),
        pch = 16,
        cex = 1.1
      );
    }

    if (nrow(eclipse_now) > 0) {
      points(
        tail(eclipse_now$ecl_lon_deg, 1),
        tail(eclipse_now$ecl_lat_deg, 1),
        pch = 4,
        cex = 1.5,
        lwd = 1.5
      );
    }

    points(
      observer_lon_deg,
      observer_lat_deg,
      pch = 3,
      cex = 1.3,
      lwd = 1.5
    );

    if (nrow(observer_eclipse_now) > 0) {
      points(
        observer_lon_deg,
        observer_lat_deg,
        pch = 8,
        cex = 1.6,
        lwd = 1.5
      );
    }

    legend(
      "bottomleft",
      legend = c(
        "Sub-moon path",
        "Eclipse centerline",
        "Current sub-moon point",
        "Current eclipse center",
        "Sky observer",
        "Observer sees eclipse"
      ),
      lty = c(1, 3, NA, NA, NA, NA),
      pch = c(NA, NA, 16, 4, 3, 8),
      lwd = c(1.3, 2, NA, NA, 1.5, 1.5),
      bty = "n"
    );

    box();
  });
};
