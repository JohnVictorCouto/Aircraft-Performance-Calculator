library(R6)

Aircraft <- R6Class(
  "Aircraft",
  private = list(
    fuel_capacity_m3 = NULL,
    fuel_density_kg_m3 = NULL,
    initial_fuel_fraction = NULL,
    weight_components = NULL,
    empty_mass_kg = NULL,
    gravity_m_s2 = NULL,
    true_air_speed_m_s = NULL,
    throttle = NULL,
    angle_of_attack_rad = NULL,
    initial_altitude_m = NULL,
    initial_velocity_m_s = NULL,
    initial_flight_path_angle_rad = NULL,
    duration_s = NULL,
    time_step_s = NULL,
    atmosphere = NULL,
    aerodynamics = NULL,
    engine = NULL,

    validate_scalar = function(name, value, lower = -Inf, upper = Inf,
                               lower_inclusive = TRUE, upper_inclusive = TRUE) {
      if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) {
        stop(sprintf("'%s' precisa ser um escalar numerico finito.", name), call. = FALSE)
      }
      ok_lower <- if (lower_inclusive) value >= lower else value > lower
      ok_upper <- if (upper_inclusive) value <= upper else value < upper
      if (!ok_lower || !ok_upper) {
        stop(sprintf("'%s' esta fora do intervalo permitido.", name), call. = FALSE)
      }
      invisible(TRUE)
    },

    validate_components = function(components, empty_mass, initial_fuel_mass) {
      required <- c("name", "mass_kg", "arm_m")
      if (!is.data.frame(components) || !all(required %in% names(components)) ||
          nrow(components) < 2L) {
        stop("weight_components deve conter name, mass_kg e arm_m.", call. = FALSE)
      }
      names <- as.character(components$name)
      if (anyNA(names) || any(!nzchar(names)) || anyDuplicated(names)) {
        stop("Os componentes precisam de nomes unicos e nao vazios.", call. = FALSE)
      }
      if (!is.numeric(components$mass_kg) || any(!is.finite(components$mass_kg)) ||
          any(components$mass_kg < 0) || !is.numeric(components$arm_m) ||
          any(!is.finite(components$arm_m))) {
        stop("mass_kg precisa ser finita e nao negativa; arm_m precisa ser finito.",
             call. = FALSE)
      }
      for (required_name in c("aircraft_empty", "fuel")) {
        if (!required_name %in% names) {
          stop(sprintf("weight_components precisa incluir '%s'.", required_name), call. = FALSE)
        }
      }
      empty_component_mass <- components$mass_kg[match("aircraft_empty", names)]
      fuel_component_mass <- components$mass_kg[match("fuel", names)]
      if (abs(empty_component_mass - empty_mass) > max(1e-8, empty_mass * 1e-8)) {
        stop("A massa do componente aircraft_empty precisa coincidir com empty_mass.",
             call. = FALSE)
      }
      if (abs(fuel_component_mass - initial_fuel_mass) > max(1e-8, initial_fuel_mass * 1e-8)) {
        stop("A massa inicial do componente fuel precisa coincidir com tanque e fracao inicial.",
             call. = FALSE)
      }
      components
    },

    fuel_mass = function() {
      private$fuel_capacity_m3 * private$fuel_density_kg_m3 * private$initial_fuel_fraction
    },

    components_at_fuel_mass = function(fuel_mass_kg) {
      components <- private$weight_components
      components$mass_kg[match("fuel", components$name)] <- max(0, fuel_mass_kg)
      components
    },

    state_metrics = function(state, throttle_override = private$throttle,
                             angle_of_attack_override = private$angle_of_attack_rad) {
      x <- state[[1]]
      altitude <- state[[2]]
      velocity <- max(0, state[[3]])
      gamma <- max(-pi / 2, min(pi / 2, state[[4]]))
      fuel_mass <- max(0, min(private$fuel_mass(), state[[5]]))
      atmosphere <- private$atmosphere$calculate(altitude)
      aero <- private$aerodynamics$calculate(
        velocity, atmosphere$density_kg_m3, angle_of_attack_override
      )
      engine <- private$engine$calculate(atmosphere$density_kg_m3, velocity,
                                         if (fuel_mass > 0) throttle_override else 0)
      components <- private$components_at_fuel_mass(fuel_mass)
      mass <- sum(components$mass_kg)
      weight <- mass * private$gravity_m_s2
      cg <- sum(components$mass_kg * components$arm_m) / mass
      list(x = x, altitude = altitude, velocity = velocity, gamma = gamma,
           fuel_mass = fuel_mass, atmosphere = atmosphere, aero = aero,
           engine = engine, mass = mass, weight = weight, cg = cg)
    },

    derivative = function(state, throttle_override, angle_of_attack_override) {
      m <- private$state_metrics(state, throttle_override, angle_of_attack_override)
      speed <- max(m$velocity, 1e-6)
      c(
        m$velocity * cos(m$gamma),
        m$velocity * sin(m$gamma),
        (m$engine$thrust_N - m$aero$drag_N) / m$mass -
          private$gravity_m_s2 * sin(m$gamma),
        (m$aero$lift_N - m$weight * cos(m$gamma)) / (m$mass * speed),
        -m$engine$fuel_flow_kg_s
      )
    },

    normalize_state = function(state) {
      state[[3]] <- max(0, state[[3]])
      state[[4]] <- max(-pi / 2, min(pi / 2, state[[4]]))
      state[[5]] <- max(0, min(private$fuel_mass(), state[[5]]))
      state
    },

    rk4_step = function(state, dt, throttle_override, angle_of_attack_override) {
      k1 <- private$derivative(state, throttle_override, angle_of_attack_override)
      k2 <- private$derivative(state + 0.5 * dt * k1,
                               throttle_override, angle_of_attack_override)
      k3 <- private$derivative(state + 0.5 * dt * k2,
                               throttle_override, angle_of_attack_override)
      k4 <- private$derivative(state + dt * k3,
                               throttle_override, angle_of_attack_override)
      private$normalize_state(state + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4))
    }
  ),
  public = list(
    initialize = function(fuel_capacity_m3, fuel_density_kg_m3,
                          initial_fuel_fraction, weight_components, empty_mass_kg,
                          true_air_speed_m_s, wing_area_m2, cl_zero,
                          cl_alpha_per_rad, cl_max, cd_zero,
                          induced_drag_factor, max_thrust_sea_level_N,
                          specific_fuel_consumption_kg_N_s, throttle,
                          angle_of_attack_rad, initial_altitude_m,
                          initial_velocity_m_s, initial_flight_path_angle_rad,
                          duration_s, time_step_s, gravity_m_s2 = 9.80665) {
      private$validate_scalar("fuel_capacity_m3", fuel_capacity_m3, 0,
                              lower_inclusive = FALSE)
      private$validate_scalar("fuel_density_kg_m3", fuel_density_kg_m3, 0,
                              lower_inclusive = FALSE)
      private$validate_scalar("initial_fuel_fraction", initial_fuel_fraction, 0, 1,
                              lower_inclusive = FALSE)
      private$validate_scalar("empty_mass_kg", empty_mass_kg, 0, lower_inclusive = FALSE)
      private$validate_scalar("true_air_speed_m_s", true_air_speed_m_s, 0,
                              lower_inclusive = FALSE)
      private$validate_scalar("wing_area_m2", wing_area_m2, 0, lower_inclusive = FALSE)
      private$validate_scalar("cl_zero", cl_zero, -3, 3)
      private$validate_scalar("cl_alpha_per_rad", cl_alpha_per_rad, 0, lower_inclusive = FALSE)
      private$validate_scalar("cl_max", cl_max, 0, lower_inclusive = FALSE)
      private$validate_scalar("cd_zero", cd_zero, 0, lower_inclusive = FALSE)
      private$validate_scalar("induced_drag_factor", induced_drag_factor, 0)
      private$validate_scalar("max_thrust_sea_level_N", max_thrust_sea_level_N, 0,
                              lower_inclusive = FALSE)
      private$validate_scalar("specific_fuel_consumption_kg_N_s",
                              specific_fuel_consumption_kg_N_s, 0,
                              lower_inclusive = FALSE)
      private$validate_scalar("throttle", throttle, 0, 1)
      private$validate_scalar("angle_of_attack_rad", angle_of_attack_rad, -pi / 2, pi / 2)
      private$validate_scalar("initial_altitude_m", initial_altitude_m, -500, 32000)
      private$validate_scalar("initial_velocity_m_s", initial_velocity_m_s, 0)
      private$validate_scalar("initial_flight_path_angle_rad",
                              initial_flight_path_angle_rad, -pi / 2, pi / 2)
      private$validate_scalar("duration_s", duration_s, 0, lower_inclusive = FALSE)
      private$validate_scalar("time_step_s", time_step_s, 0, lower_inclusive = FALSE)
      private$validate_scalar("gravity_m_s2", gravity_m_s2, 0, lower_inclusive = FALSE)
      if (ceiling(duration_s / time_step_s) > 100000) {
        stop("A simulacao esta limitada a 100000 passos para manter memoria controlada.",
             call. = FALSE)
      }

      private$fuel_capacity_m3 <- fuel_capacity_m3
      private$fuel_density_kg_m3 <- fuel_density_kg_m3
      private$initial_fuel_fraction <- initial_fuel_fraction
      private$empty_mass_kg <- empty_mass_kg
      private$gravity_m_s2 <- gravity_m_s2
      private$true_air_speed_m_s <- true_air_speed_m_s
      private$throttle <- throttle
      private$angle_of_attack_rad <- angle_of_attack_rad
      private$initial_altitude_m <- initial_altitude_m
      private$initial_velocity_m_s <- initial_velocity_m_s
      private$initial_flight_path_angle_rad <- initial_flight_path_angle_rad
      private$duration_s <- duration_s
      private$time_step_s <- time_step_s
      private$weight_components <- private$validate_components(
        weight_components, empty_mass_kg, private$fuel_mass()
      )
      private$atmosphere <- Atmosphere$new(gravity_m_s2)
      private$aerodynamics <- Aerodynamics$new(
        wing_area_m2, cl_zero, cl_alpha_per_rad, cl_max, cd_zero,
        induced_drag_factor
      )
      private$engine <- Engine$new(
        max_thrust_sea_level_N, specific_fuel_consumption_kg_N_s
      )
    },

    get_fuel_capacity_m3 = function() private$fuel_capacity_m3,
    get_fuel_density_kg_m3 = function() private$fuel_density_kg_m3,
    get_initial_fuel_fraction = function() private$initial_fuel_fraction,
    get_throttle = function() private$throttle,
    get_angle_of_attack = function() private$angle_of_attack_rad,
    get_weight_components = function() private$weight_components,
    get_initial_velocity = function() private$initial_velocity_m_s,
    get_initial_altitude = function() private$initial_altitude_m,
    get_duration = function() private$duration_s,
    get_time_step = function() private$time_step_s,
    get_gravity = function() private$gravity_m_s2,

    set_fuel_capacity_m3 = function(value) {
      private$validate_scalar("fuel_capacity_m3", value, 0, lower_inclusive = FALSE)
      new_fuel_mass <- value * private$fuel_density_kg_m3 * private$initial_fuel_fraction
      updated <- private$weight_components
      updated$mass_kg[match("fuel", updated$name)] <- new_fuel_mass
      private$fuel_capacity_m3 <- value
      private$weight_components <- updated
    },
    set_fuel_density_kg_m3 = function(value) {
      private$validate_scalar("fuel_density_kg_m3", value, 0, lower_inclusive = FALSE)
      new_fuel_mass <- private$fuel_capacity_m3 * value * private$initial_fuel_fraction
      updated <- private$weight_components
      updated$mass_kg[match("fuel", updated$name)] <- new_fuel_mass
      private$fuel_density_kg_m3 <- value
      private$weight_components <- updated
    },
    set_initial_fuel_fraction = function(value) {
      private$validate_scalar("initial_fuel_fraction", value, 0, 1,
                              lower_inclusive = FALSE)
      new_fuel_mass <- private$fuel_capacity_m3 * private$fuel_density_kg_m3 * value
      updated <- private$weight_components
      updated$mass_kg[match("fuel", updated$name)] <- new_fuel_mass
      private$initial_fuel_fraction <- value
      private$weight_components <- updated
    },
    set_weight_components = function(value) {
      private$weight_components <- private$validate_components(
        value, private$empty_mass_kg, private$fuel_mass()
      )
    },
    set_empty_mass = function(value) {
      private$validate_scalar("empty_mass_kg", value, 0, lower_inclusive = FALSE)
      updated <- private$weight_components
      updated$mass_kg[match("aircraft_empty", updated$name)] <- value
      private$empty_mass_kg <- value
      private$weight_components <- updated
    },
    set_throttle = function(value) {
      private$validate_scalar("throttle", value, 0, 1)
      private$throttle <- value
    },
    set_angle_of_attack = function(value) {
      private$validate_scalar("angle_of_attack_rad", value, -pi / 2, pi / 2)
      private$angle_of_attack_rad <- value
    },
    set_initial_altitude = function(value) {
      private$validate_scalar("initial_altitude_m", value, -500, 32000)
      private$initial_altitude_m <- value
    },
    set_initial_velocity = function(value) {
      private$validate_scalar("initial_velocity_m_s", value, 0)
      private$initial_velocity_m_s <- value
    },
    set_duration = function(value) {
      private$validate_scalar("duration_s", value, 0, lower_inclusive = FALSE)
      if (ceiling(value / private$time_step_s) > 100000) {
        stop("A simulacao esta limitada a 100000 passos.", call. = FALSE)
      }
      private$duration_s <- value
    },
    set_time_step = function(value) {
      private$validate_scalar("time_step_s", value, 0, lower_inclusive = FALSE)
      if (ceiling(private$duration_s / value) > 100000) {
        stop("A simulacao esta limitada a 100000 passos.", call. = FALSE)
      }
      private$time_step_s <- value
    },

    calculate_range = function(reserve_fraction = 0) {
      private$validate_scalar("reserve_fraction", reserve_fraction, 0, 1,
                              upper_inclusive = FALSE)
      self$calculate_endurance() * private$true_air_speed_m_s * (1 - reserve_fraction)
    },
    calculate_endurance = function() {
      atmosphere <- private$atmosphere$calculate(private$initial_altitude_m)
      engine <- private$engine$calculate(atmosphere$density_kg_m3,
                                         private$true_air_speed_m_s,
                                         private$throttle)
      if (engine$fuel_flow_kg_s <= 0) return(Inf)
      private$fuel_mass() / engine$fuel_flow_kg_s
    },
    calculate_total_mass = function(fuel_mass_kg = private$fuel_mass()) {
      sum(private$components_at_fuel_mass(fuel_mass_kg)$mass_kg)
    },
    calculate_total_weight = function(fuel_mass_kg = private$fuel_mass()) {
      self$calculate_total_mass(fuel_mass_kg) * private$gravity_m_s2
    },
    calculate_cg_position = function(fuel_mass_kg = private$fuel_mass()) {
      components <- private$components_at_fuel_mass(fuel_mass_kg)
      sum(components$mass_kg * components$arm_m) / sum(components$mass_kg)
    },
    calculate_climb_rate = function(altitude_m, velocity_m_s = private$initial_velocity_m_s) {
      atmosphere <- private$atmosphere$calculate(altitude_m)
      aero <- private$aerodynamics$calculate(
        velocity_m_s, atmosphere$density_kg_m3, private$angle_of_attack_rad
      )
      engine <- private$engine$calculate(atmosphere$density_kg_m3,
                                         velocity_m_s, private$throttle)
      weight <- self$calculate_total_weight()
      list(
        rate_m_s = velocity_m_s * (engine$thrust_N - aero$drag_N) / weight,
        thrust_N = engine$thrust_N,
        drag_N = aero$drag_N,
        lift_N = aero$lift_N,
        stalled = aero$stalled
      )
    },
    calculate_turn = function(velocity_m_s, bank_angle_rad,
                              altitude_m = private$initial_altitude_m) {
      if (!is.finite(velocity_m_s) || velocity_m_s <= 0 || !is.finite(bank_angle_rad) ||
          bank_angle_rad <= 0 || bank_angle_rad >= pi / 2) {
        stop("Velocidade deve ser positiva e bank_angle precisa estar entre 0 e pi/2.",
             call. = FALSE)
      }
      atmosphere <- private$atmosphere$calculate(altitude_m)
      required_cl <- (self$calculate_total_weight() / cos(bank_angle_rad)) /
        (0.5 * atmosphere$density_kg_m3 * velocity_m_s^2 *
           private$aerodynamics$get_wing_area())
      list(
        load_factor = 1 / cos(bank_angle_rad),
        turn_rate_rad_s = private$gravity_m_s2 * tan(bank_angle_rad) / velocity_m_s,
        turn_radius_m = velocity_m_s^2 /
          (private$gravity_m_s2 * tan(bank_angle_rad)),
        required_cl = required_cl,
        stall_likely = required_cl > private$aerodynamics$get_cl_max()
      )
    },

    simulate_flight = function(duration_s = private$duration_s,
                               initial_flight_path_angle_rad = private$initial_flight_path_angle_rad,
                               throttle_override = private$throttle,
                               angle_of_attack_override = private$angle_of_attack_rad) {
      private$validate_scalar("duration_s", duration_s, 0, lower_inclusive = FALSE)
      private$validate_scalar("initial_flight_path_angle_rad",
                              initial_flight_path_angle_rad, -pi / 2, pi / 2)
      private$validate_scalar("throttle_override", throttle_override, 0, 1)
      private$validate_scalar("angle_of_attack_override", angle_of_attack_override,
                              -pi / 2, pi / 2)
      steps <- ceiling(duration_s / private$time_step_s)
      if (steps > 100000) stop("A simulacao excede 100000 passos.", call. = FALSE)
      state <- c(0, private$initial_altitude_m, private$initial_velocity_m_s,
                 initial_flight_path_angle_rad, private$fuel_mass())
      times <- 0
      states <- matrix(state, nrow = 1)
      elapsed <- 0
      for (i in seq_len(steps)) {
        dt <- min(private$time_step_s, duration_s - elapsed)
        if (dt <= 0) break
        state <- private$rk4_step(state, dt, throttle_override,
                                  angle_of_attack_override)
        elapsed <- elapsed + dt
        times <- c(times, elapsed)
        states <- rbind(states, state)
      }
      colnames(states) <- c("x_m", "altitude_m", "velocity_m_s",
                            "flight_path_angle_rad", "fuel_mass_kg")
      history <- as.data.frame(states)
      history$time_s <- times
      metrics <- lapply(seq_len(nrow(history)), function(i) {
        private$state_metrics(as.numeric(history[i, c(
          "x_m", "altitude_m", "velocity_m_s", "flight_path_angle_rad", "fuel_mass_kg"
        )]), throttle_override, angle_of_attack_override)
      })
      history$mass_kg <- vapply(metrics, `[[`, numeric(1), "mass")
      history$weight_N <- vapply(metrics, `[[`, numeric(1), "weight")
      history$cg_m <- vapply(metrics, `[[`, numeric(1), "cg")
      history$temperature_K <- vapply(metrics, function(x) x$atmosphere$temperature_K, numeric(1))
      history$pressure_Pa <- vapply(metrics, function(x) x$atmosphere$pressure_Pa, numeric(1))
      history$density_kg_m3 <- vapply(metrics, function(x) x$atmosphere$density_kg_m3, numeric(1))
      history$cl <- vapply(metrics, function(x) x$aero$cl, numeric(1))
      history$cd <- vapply(metrics, function(x) x$aero$cd, numeric(1))
      history$lift_N <- vapply(metrics, function(x) x$aero$lift_N, numeric(1))
      history$drag_N <- vapply(metrics, function(x) x$aero$drag_N, numeric(1))
      history$stalled <- vapply(metrics, function(x) x$aero$stalled, logical(1))
      history$thrust_N <- vapply(metrics, function(x) x$engine$thrust_N, numeric(1))
      history$fuel_flow_kg_s <- vapply(metrics, function(x) x$engine$fuel_flow_kg_s, numeric(1))
      list(
        history = history,
        elapsed_time_s = tail(history$time_s, 1),
        final_velocity_m_s = tail(history$velocity_m_s, 1),
        final_altitude_m = tail(history$altitude_m, 1),
        altitude_change_m = tail(history$altitude_m, 1) - history$altitude_m[[1]],
        final_flight_path_angle_rad = tail(history$flight_path_angle_rad, 1),
        horizontal_distance_m = tail(history$x_m, 1),
        initial_mass_kg = history$mass_kg[[1]],
        final_mass_kg = tail(history$mass_kg, 1),
        initial_fuel_mass_kg = history$fuel_mass_kg[[1]],
        final_fuel_mass_kg = tail(history$fuel_mass_kg, 1),
        fuel_burned_kg = history$fuel_mass_kg[[1]] - tail(history$fuel_mass_kg, 1),
        initial_cg_m = history$cg_m[[1]],
        final_cg_m = tail(history$cg_m, 1),
        stall_occurred = any(history$stalled)
      )
    },

    getData = function() {
      simulation <- self$simulate_flight()
      initial_atmosphere <- private$atmosphere$calculate(private$initial_altitude_m)
      initial_aero <- private$aerodynamics$calculate(
        private$initial_velocity_m_s, initial_atmosphere$density_kg_m3,
        private$angle_of_attack_rad
      )
      initial_engine <- private$engine$calculate(
        initial_atmosphere$density_kg_m3, private$initial_velocity_m_s,
        private$throttle
      )
      list(
        fuel_capacity_m3 = private$fuel_capacity_m3,
        fuel_density_kg_m3 = private$fuel_density_kg_m3,
        initial_fuel_fraction = private$initial_fuel_fraction,
        initial_fuel_mass_kg = private$fuel_mass(),
        true_air_speed_m_s = private$true_air_speed_m_s,
        weight_components = private$weight_components,
        empty_mass_kg = private$empty_mass_kg,
        gravity_m_s2 = private$gravity_m_s2,
        wing_area_m2 = private$aerodynamics$get_wing_area(),
        cl_zero = private$aerodynamics$get_cl_zero(),
        cl_alpha_per_rad = private$aerodynamics$get_cl_alpha(),
        cl_max = private$aerodynamics$get_cl_max(),
        cd_zero = private$aerodynamics$get_cd_zero(),
        induced_drag_factor = private$aerodynamics$get_induced_drag_factor(),
        max_thrust_sea_level_N = private$engine$get_max_thrust(),
        specific_fuel_consumption_kg_N_s = private$engine$get_sfc(),
        throttle = private$throttle,
        angle_of_attack_rad = private$angle_of_attack_rad,
        initial_altitude_m = private$initial_altitude_m,
        initial_velocity_m_s = private$initial_velocity_m_s,
        initial_flight_path_angle_rad = private$initial_flight_path_angle_rad,
        duration_s = private$duration_s,
        time_step_s = private$time_step_s,
        initial_atmosphere = initial_atmosphere,
        initial_aero = initial_aero,
        initial_engine = initial_engine,
        initial_mass_kg = self$calculate_total_mass(),
        initial_weight_N = self$calculate_total_weight(),
        initial_cg_m = self$calculate_cg_position(),
        endurance_s = self$calculate_endurance(),
        estimated_range_m = self$calculate_range(),
        simulation = simulation
      )
    }
  )
)
