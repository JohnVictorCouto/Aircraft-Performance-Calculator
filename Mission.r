library(R6)

Mission <- R6Class(
  "Mission",
  private = list(
    aircraft = NULL,
    reserve_fraction = NULL,
    target_altitude_m = NULL,
    service_climb_rate_m_s = NULL,
    ceiling_search_max_m = NULL,
    bank_angle_rad = NULL,
    descent_angle_rad = NULL,
    descent_duration_s = NULL,

    find_service_ceiling = function() {
      low <- 0
      high <- private$ceiling_search_max_m
      low_rate <- private$aircraft$calculate_climb_rate(low)$rate_m_s
      high_rate <- private$aircraft$calculate_climb_rate(high)$rate_m_s
      if (low_rate < private$service_climb_rate_m_s) return(0)
      if (high_rate >= private$service_climb_rate_m_s) return(high)
      for (i in seq_len(60)) {
        mid <- (low + high) / 2
        mid_rate <- private$aircraft$calculate_climb_rate(mid)$rate_m_s
        if (mid_rate >= private$service_climb_rate_m_s) low <- mid else high <- mid
      }
      (low + high) / 2
    },

    time_to_altitude = function(history, target_altitude) {
      reached <- which(history$altitude_m >= target_altitude)
      if (length(reached) == 0L) return(NA_real_)
      index <- reached[[1]]
      if (index == 1L) return(0)
      t0 <- history$time_s[[index - 1L]]
      t1 <- history$time_s[[index]]
      h0 <- history$altitude_m[[index - 1L]]
      h1 <- history$altitude_m[[index]]
      if (h1 == h0) return(t1)
      t0 + (target_altitude - h0) / (h1 - h0) * (t1 - t0)
    }
  ),
  public = list(
    initialize = function(aircraft, reserve_fraction = 0.15,
                          target_altitude_m = 1000,
                          service_climb_rate_m_s = 0.5,
                          ceiling_search_max_m = 30000,
                          bank_angle_rad = pi / 6,
                          descent_angle_rad = -pi / 60,
                          descent_duration_s = 30) {
      values <- c(reserve_fraction, target_altitude_m, service_climb_rate_m_s,
                  ceiling_search_max_m, bank_angle_rad, descent_angle_rad,
                  descent_duration_s)
      if (any(!is.finite(values)) || reserve_fraction < 0 || reserve_fraction >= 1 ||
          target_altitude_m < 0 || service_climb_rate_m_s < 0 ||
          ceiling_search_max_m <= 0 || ceiling_search_max_m > 32000 ||
          bank_angle_rad <= 0 || bank_angle_rad >= pi / 2 ||
          descent_angle_rad >= 0 || descent_angle_rad <= -pi / 2 ||
          descent_duration_s <= 0) {
        stop("Parametros da missao invalidos.", call. = FALSE)
      }
      private$aircraft <- aircraft
      private$reserve_fraction <- reserve_fraction
      private$target_altitude_m <- target_altitude_m
      private$service_climb_rate_m_s <- service_climb_rate_m_s
      private$ceiling_search_max_m <- ceiling_search_max_m
      private$bank_angle_rad <- bank_angle_rad
      private$descent_angle_rad <- descent_angle_rad
      private$descent_duration_s <- descent_duration_s
    },

    analyze = function(aircraft_data) {
      history <- aircraft_data$simulation$history
      climb <- private$aircraft$calculate_climb_rate(aircraft_data$initial_altitude_m)
      turn <- private$aircraft$calculate_turn(
        aircraft_data$initial_velocity_m_s, private$bank_angle_rad
      )
      descent <- private$aircraft$simulate_flight(
        duration_s = private$descent_duration_s,
        initial_flight_path_angle_rad = private$descent_angle_rad,
        throttle_override = 0
      )
      ceiling <- private$find_service_ceiling()
      ceiling_at_search_limit <- ceiling == private$ceiling_search_max_m &&
        private$aircraft$calculate_climb_rate(ceiling)$rate_m_s >=
          private$service_climb_rate_m_s
      list(
        reserve_fraction = private$reserve_fraction,
        range_with_reserve_m = aircraft_data$estimated_range_m *
          (1 - private$reserve_fraction),
        initial_climb_rate_m_s = climb$rate_m_s,
        time_to_target_altitude_s = private$time_to_altitude(
          history, private$target_altitude_m
        ),
        target_altitude_m = private$target_altitude_m,
        service_climb_rate_m_s = private$service_climb_rate_m_s,
        ceiling_search_max_m = private$ceiling_search_max_m,
        service_ceiling_m = ceiling,
        ceiling_at_search_limit = ceiling_at_search_limit,
        turn_bank_angle_rad = private$bank_angle_rad,
        turn_load_factor = turn$load_factor,
        turn_rate_rad_s = turn$turn_rate_rad_s,
        turn_radius_m = turn$turn_radius_m,
        turn_required_cl = turn$required_cl,
        turn_stall_likely = turn$stall_likely,
        descent_angle_rad = private$descent_angle_rad,
        descent_duration_s = private$descent_duration_s,
        descent_horizontal_distance_m = descent$horizontal_distance_m,
        descent_altitude_change_m = descent$altitude_change_m,
        descent_final_velocity_m_s = descent$final_velocity_m_s
      )
    }
  )
)
