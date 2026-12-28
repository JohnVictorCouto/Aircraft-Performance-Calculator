source("Atmosphere.r")
source("Aerodynamics.r")
source("Engine.r")
source("Aircraft.r")
source("Mission.r")
source("Reporter.r")

fuel_capacity_m3 <- 3.785411784
fuel_density_kg_m3 <- 800
initial_fuel_fraction <- 0.9
empty_mass_kg <- 5000
gravity_m_s2 <- 9.80665
payload_mass_kg <- 22241.1080763025 / 9.80665
fuel_mass_kg <- fuel_capacity_m3 * fuel_density_kg_m3 * initial_fuel_fraction

skywing_aircraft <- Aircraft$new(
  fuel_capacity_m3 = fuel_capacity_m3,
  fuel_density_kg_m3 = fuel_density_kg_m3,
  initial_fuel_fraction = initial_fuel_fraction,
  weight_components = data.frame(
    name = c("aircraft_empty", "payload", "fuel"),
    mass_kg = c(empty_mass_kg, payload_mass_kg, fuel_mass_kg),
    arm_m = c(0.5, 1.2, 0.3)
  ),
  empty_mass_kg = empty_mass_kg,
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
  angle_of_attack_rad = 0.11,
  initial_altitude_m = 0,
  initial_velocity_m_s = 100,
  initial_flight_path_angle_rad = 0,
  duration_s = 120,
  time_step_s = 0.5,
  gravity_m_s2 = gravity_m_s2
)

reporter <- Reporter$new(
  Aircraft = skywing_aircraft,
  Mission = Mission$new(
    aircraft = skywing_aircraft,
    reserve_fraction = 0.15,
    target_altitude_m = 100,
    service_climb_rate_m_s = 0.5,
    ceiling_search_max_m = 30000,
    bank_angle_rad = pi / 6,
    descent_angle_rad = -pi / 60
  )
)
reporter$pretty_print()
reporter$save_info_to_file("aircraft_performance_analysis.txt")
