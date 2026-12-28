source("Atmosphere.r")
source("Aerodynamics.r")
source("Engine.r")
source("Aircraft.r")
source("Mission.r")
source("Reporter.r")

make_test_aircraft <- function(time_step = 0.5, duration = 120,
                               fuel_fraction = 0.9, angle_of_attack = 0.11) {
  capacity <- 3.785411784
  density <- 800
  gravity <- 9.80665
  empty_mass <- 5000
  fuel_mass <- capacity * density * fuel_fraction
  payload_mass <- 22241.1080763025 / gravity
  Aircraft$new(
    fuel_capacity_m3 = capacity,
    fuel_density_kg_m3 = density,
    initial_fuel_fraction = fuel_fraction,
    weight_components = data.frame(
      name = c("aircraft_empty", "payload", "fuel"),
      mass_kg = c(empty_mass, payload_mass, fuel_mass),
      arm_m = c(0.5, 1.2, 0.3)
    ),
    empty_mass_kg = empty_mass,
    true_air_speed_m_s = 77.16666666666667,
    wing_area_m2 = 20,
    cl_zero = 0.2,
    cl_alpha_per_rad = 5.5,
    cl_max = 1.4,
    cd_zero = 0.025,
    induced_drag_factor = 0.045,
    max_thrust_sea_level_N = 60000,
    specific_fuel_consumption_kg_N_s = 0.000018,
    throttle = 0.15,
    angle_of_attack_rad = angle_of_attack,
    initial_altitude_m = 0,
    initial_velocity_m_s = 100,
    initial_flight_path_angle_rad = 0,
    duration_s = duration,
    time_step_s = time_step,
    gravity_m_s2 = gravity
  )
}

expect_error <- function(expression, pattern) {
  message <- tryCatch({
    force(expression)
    NULL
  }, error = function(error) conditionMessage(error))
  stopifnot(!is.null(message), grepl(pattern, message, fixed = TRUE))
}

atmosphere <- Atmosphere$new()
sea_level <- atmosphere$calculate(0)
eleven_km <- atmosphere$calculate(11000)
stopifnot(isTRUE(all.equal(sea_level$temperature_K, 288.15, tolerance = 1e-10)))
stopifnot(isTRUE(all.equal(sea_level$pressure_Pa, 101325, tolerance = 1e-10)))
stopifnot(isTRUE(all.equal(sea_level$density_kg_m3, 1.225, tolerance = 1e-3)))
stopifnot(isTRUE(all.equal(eleven_km$temperature_K, 216.65, tolerance = 1e-10)))
stopifnot(eleven_km$density_kg_m3 < sea_level$density_kg_m3)
stopifnot(atmosphere$calculate(25000)$density_kg_m3 < atmosphere$calculate(20000)$density_kg_m3)

aero <- Aerodynamics$new(20, 0.2, 5.5, 1.4, 0.025, 0.045)
aero_result <- aero$calculate(100, sea_level$density_kg_m3, 0.11)
stopifnot(isTRUE(all.equal(aero_result$cl, 0.805, tolerance = 1e-12)))
stopifnot(isTRUE(all.equal(aero_result$cd, 0.025 + 0.045 * 0.805^2,
                           tolerance = 1e-12)))
stall_result <- aero$calculate(100, sea_level$density_kg_m3, 0.5)
stopifnot(stall_result$stalled, stall_result$cl == 1.4)

engine <- Engine$new(60000, 0.000018)
engine_sl <- engine$calculate(sea_level$density_kg_m3, 100, 0.15)
engine_high <- engine$calculate(atmosphere$calculate(10000)$density_kg_m3, 100, 0.15)
stopifnot(engine_high$thrust_N < engine_sl$thrust_N)
stopifnot(engine_sl$fuel_flow_kg_s > 0)

aircraft <- make_test_aircraft()
data <- aircraft$getData()
stopifnot(isTRUE(all.equal(data$initial_fuel_mass_kg,
                           3.785411784 * 800 * 0.9, tolerance = 1e-12)))
stopifnot(data$simulation$fuel_burned_kg > 0)
stopifnot(data$simulation$final_fuel_mass_kg < data$simulation$initial_fuel_mass_kg)
stopifnot(data$simulation$final_mass_kg < data$initial_mass_kg)
stopifnot(data$simulation$final_cg_m != data$simulation$initial_cg_m)
stopifnot(tail(data$simulation$history$density_kg_m3, 1) <
            data$simulation$history$density_kg_m3[[1]])
stopifnot(is.finite(data$simulation$horizontal_distance_m))
stopifnot(data$simulation$elapsed_time_s == 120)
stopifnot(data$endurance_s > data$duration_s)
stopifnot(data$estimated_range_m > 0)

mission <- Mission$new(aircraft, target_altitude_m = 100)
mission_data <- mission$analyze(data)
stopifnot(isTRUE(all.equal(mission_data$range_with_reserve_m,
                           0.85 * data$estimated_range_m, tolerance = 1e-10)))
stopifnot(is.finite(mission_data$service_ceiling_m))
stopifnot(mission_data$time_to_target_altitude_s > 0)
stopifnot(mission_data$descent_altitude_change_m < 0)
stopifnot(mission_data$turn_radius_m > 0)

fine_data <- make_test_aircraft(time_step = 0.25)$getData()
coarse_x <- data$simulation$horizontal_distance_m
fine_x <- fine_data$simulation$horizontal_distance_m
stopifnot(abs(coarse_x - fine_x) < 0.1)

reporter <- Reporter$new(aircraft, mission)
report <- paste(reporter$format_lines(), collapse = "\n")
for (field in c("Fuel Tank Capacity", "Fuel Density", "Initial Fuel Fraction",
                "aircraft_empty", "payload", "fuel", "CL Slope", "Zero-Lift Drag",
                "Maximum Sea-Level Thrust", "Specific Fuel Consumption", "Throttle",
                "Initial Altitude", "Initial Velocity", "Simulation Duration",
                "Integration Time Step", "Atmospheric Temperature", "Initial Fuel Flow",
                "Fuel Burned", "Fuel Remaining", "Time to Target Altitude",
                "Service Ceiling", "Turn Radius", "Descent Altitude Change")) {
  stopifnot(grepl(field, report, fixed = TRUE))
}

expect_error(make_test_aircraft(fuel_fraction = 0), "initial_fuel_fraction")
expect_error(make_test_aircraft(angle_of_attack = pi), "angle_of_attack_rad")
expect_error(atmosphere$calculate(33000), "altitude")
expect_error(engine$calculate(1.2, 100, 1.1), "throttle")
expect_error(aircraft$set_throttle(1.1), "throttle")
updated_aircraft <- make_test_aircraft()
updated_aircraft$set_initial_fuel_fraction(0.8)
stopifnot(isTRUE(all.equal(updated_aircraft$get_weight_components()$mass_kg[
  updated_aircraft$get_weight_components()$name == "fuel"
], 3.785411784 * 800 * 0.8, tolerance = 1e-12)))

cat("All atmosphere, aerodynamics, engine, aircraft, mission and RK4 checks passed.\n")
