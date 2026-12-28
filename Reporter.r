library(R6)

Reporter <- R6Class(
  "Reporter",
  private = list(Aircraft = NULL, Mission = NULL),
  public = list(
    initialize = function(Aircraft, Mission) {
      private$Aircraft <- Aircraft
      private$Mission <- Mission
    },

    getData = function() {
      aircraft_data <- private$Aircraft$getData()
      aircraft_data$mission <- private$Mission$analyze(aircraft_data)
      aircraft_data
    },

    format_lines = function() {
      results <- self$getData()
      components <- results$weight_components
      component_lines <- sprintf(
        "  %s: mass = %.3f kg; arm = %.6f m; weight = %.3f N; moment = %.3f N*m",
        components$name,
        components$mass_kg,
        components$arm_m,
        components$mass_kg * results$gravity_m_s2,
        components$mass_kg * results$gravity_m_s2 * components$arm_m
      )
      simulation <- results$simulation
      mission <- results$mission

      c(
        "=== Aircraft, Atmosphere, Aerodynamics and Engine Inputs (SI) ===",
        sprintf("Fuel Tank Capacity: %.9f m^3", results$fuel_capacity_m3),
        sprintf("Fuel Density: %.3f kg/m^3", results$fuel_density_kg_m3),
        sprintf("Initial Fuel Fraction: %.4f", results$initial_fuel_fraction),
        sprintf("Initial Fuel Mass: %.3f kg", results$initial_fuel_mass_kg),
        sprintf("True Air Speed for Range Estimate: %.6f m/s", results$true_air_speed_m_s),
        "Mass Components (used for total mass and CG):",
        component_lines,
        sprintf("Empty Aircraft Mass: %.3f kg", results$empty_mass_kg),
        sprintf("Gravity: %.6f m/s^2", results$gravity_m_s2),
        sprintf("Wing Area: %.3f m^2", results$wing_area_m2),
        sprintf("CL at Zero Angle: %.5f", results$cl_zero),
        sprintf("CL Slope: %.5f 1/rad", results$cl_alpha_per_rad),
        sprintf("Maximum Absolute CL: %.5f", results$cl_max),
        sprintf("Zero-Lift Drag Coefficient: %.5f", results$cd_zero),
        sprintf("Induced Drag Factor: %.5f", results$induced_drag_factor),
        sprintf("Maximum Sea-Level Thrust: %.3f N", results$max_thrust_sea_level_N),
        sprintf("Specific Fuel Consumption: %.9g kg/(N*s)",
                results$specific_fuel_consumption_kg_N_s),
        sprintf("Throttle: %.4f", results$throttle),
        sprintf("Angle of Attack: %.6f rad", results$angle_of_attack_rad),
        sprintf("Initial Altitude: %.3f m", results$initial_altitude_m),
        sprintf("Initial Velocity: %.3f m/s", results$initial_velocity_m_s),
        sprintf("Initial Flight Path Angle: %.6f rad", results$initial_flight_path_angle_rad),
        sprintf("Simulation Duration: %.3f s", results$duration_s),
        sprintf("Integration Time Step: %.3f s", results$time_step_s),
        "",
        "=== Initial Conditions ===",
        sprintf("Atmospheric Temperature: %.3f K", results$initial_atmosphere$temperature_K),
        sprintf("Atmospheric Pressure: %.3f Pa", results$initial_atmosphere$pressure_Pa),
        sprintf("Atmospheric Density: %.6f kg/m^3", results$initial_atmosphere$density_kg_m3),
        sprintf("Speed of Sound: %.3f m/s", results$initial_atmosphere$speed_of_sound_m_s),
        sprintf("Dynamic Pressure: %.3f Pa", results$initial_aero$dynamic_pressure_Pa),
        sprintf("Lift Coefficient at Initial Angle: %.5f", results$initial_aero$cl),
        sprintf("Drag Coefficient at Initial Angle: %.5f", results$initial_aero$cd),
        sprintf("Initial Lift: %.3f N", results$initial_aero$lift_N),
        sprintf("Initial Drag: %.3f N", results$initial_aero$drag_N),
        sprintf("Initial Stall Flag: %s", results$initial_aero$stalled),
        sprintf("Initial Engine Thrust: %.3f N", results$initial_engine$thrust_N),
        sprintf("Initial Fuel Flow: %.6f kg/s", results$initial_engine$fuel_flow_kg_s),
        sprintf("Initial Total Mass: %.3f kg", results$initial_mass_kg),
        sprintf("Initial Total Weight: %.3f N", results$initial_weight_N),
        sprintf("Initial Center of Gravity: %.6f m", results$initial_cg_m),
        "",
        "=== Range and Endurance Estimates ===",
        sprintf("Endurance at Initial Conditions: %.3f s", results$endurance_s),
        sprintf("Range at Constant True Air Speed: %.3f m", results$estimated_range_m),
        sprintf("Range with %.1f%% Fuel Reserve: %.3f m",
                100 * mission$reserve_fraction, mission$range_with_reserve_m),
        "",
        "=== RK4 Time-Domain Flight Simulation ===",
        sprintf("Elapsed Time: %.3f s", simulation$elapsed_time_s),
        sprintf("Final Velocity: %.6f m/s", simulation$final_velocity_m_s),
        sprintf("Final Altitude: %.6f m", simulation$final_altitude_m),
        sprintf("Final Flight Path Angle: %.6f rad", simulation$final_flight_path_angle_rad),
        sprintf("Horizontal Distance: %.6f m", simulation$horizontal_distance_m),
        sprintf("Fuel Burned: %.6f kg", simulation$fuel_burned_kg),
        sprintf("Fuel Remaining: %.6f kg", simulation$final_fuel_mass_kg),
        sprintf("Mass Change: %.6f kg", simulation$initial_fuel_mass_kg -
                  simulation$final_fuel_mass_kg),
        sprintf("CG Change: %.9f m", simulation$final_cg_m - simulation$initial_cg_m),
        sprintf("Stall Occurred: %s", simulation$stall_occurred),
        "",
        "=== Mission Performance ===",
        sprintf("Initial Estimated Climb Rate: %.6f m/s", mission$initial_climb_rate_m_s),
        sprintf("Target Altitude: %.3f m", mission$target_altitude_m),
        sprintf("Time to Target Altitude: %s s",
                ifelse(is.na(mission$time_to_target_altitude_s), "not reached",
                       sprintf("%.3f", mission$time_to_target_altitude_s))),
        sprintf("Service Ceiling Search Limit: %.3f m", mission$ceiling_search_max_m),
        sprintf("Service Ceiling (%.3f m/s climb criterion): %.3f m%s",
                mission$service_climb_rate_m_s, mission$service_ceiling_m,
                ifelse(mission$ceiling_at_search_limit, " or higher", "")),
        sprintf("Turn Bank Angle: %.6f rad", mission$turn_bank_angle_rad),
        sprintf("Turn Load Factor: %.6f", mission$turn_load_factor),
        sprintf("Turn Required CL: %.6f", mission$turn_required_cl),
        sprintf("Turn Stall Likely: %s", mission$turn_stall_likely),
        sprintf("Turn Rate: %.6f rad/s", mission$turn_rate_rad_s),
        sprintf("Turn Radius: %.3f m", mission$turn_radius_m),
        sprintf("Descent Angle: %.6f rad", mission$descent_angle_rad),
        sprintf("Descent Simulation Duration: %.3f s", mission$descent_duration_s),
        sprintf("Descent Horizontal Distance: %.3f m",
                mission$descent_horizontal_distance_m),
        sprintf("Descent Altitude Change: %.3f m", mission$descent_altitude_change_m),
        sprintf("Descent Final Velocity: %.3f m/s", mission$descent_final_velocity_m_s)
      )
    },

    pretty_print = function() {
      cat(paste(self$format_lines(), collapse = "\n"), "\n")
    },

    save_info_to_file = function(filename = "aircraft_performance_analysis.txt") {
      writeLines(self$format_lines(), con = filename, useBytes = TRUE)
    }
  )
)
