library(R6)

Engine <- R6Class(
  "Engine",
  public = list(
    initialize = function(max_thrust_sea_level_N, specific_fuel_consumption_kg_N_s,
                          reference_density_kg_m3 = 1.225) {
      values <- c(max_thrust_sea_level_N, specific_fuel_consumption_kg_N_s,
                  reference_density_kg_m3)
      if (any(!is.finite(values)) || max_thrust_sea_level_N <= 0 ||
          specific_fuel_consumption_kg_N_s <= 0 || reference_density_kg_m3 <= 0) {
        stop("Parametros de motor precisam ser finitos e positivos.", call. = FALSE)
      }
      private$max_thrust_sea_level_N <- max_thrust_sea_level_N
      private$specific_fuel_consumption_kg_N_s <- specific_fuel_consumption_kg_N_s
      private$reference_density_kg_m3 <- reference_density_kg_m3
    },
    calculate = function(density_kg_m3, velocity_m_s, throttle) {
      if (any(!is.finite(c(density_kg_m3, velocity_m_s, throttle))) ||
          density_kg_m3 < 0 || velocity_m_s < 0 || throttle < 0 || throttle > 1) {
        stop("Densidade, velocidade ou throttle do motor invalido.", call. = FALSE)
      }
      density_ratio <- density_kg_m3 / private$reference_density_kg_m3
      speed_factor <- max(0.4, 1 - velocity_m_s / 1000)
      thrust <- private$max_thrust_sea_level_N * throttle * density_ratio^0.7 * speed_factor
      list(
        thrust_N = thrust,
        fuel_flow_kg_s = thrust * private$specific_fuel_consumption_kg_N_s,
        density_ratio = density_ratio,
        speed_factor = speed_factor
      )
    },
    get_max_thrust = function() private$max_thrust_sea_level_N,
    get_sfc = function() private$specific_fuel_consumption_kg_N_s
  ),
  private = list(
    max_thrust_sea_level_N = NULL,
    specific_fuel_consumption_kg_N_s = NULL,
    reference_density_kg_m3 = NULL
  )
)
