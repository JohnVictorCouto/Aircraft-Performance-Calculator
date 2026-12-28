library(R6)

Atmosphere <- R6Class(
  "Atmosphere",
  public = list(
    initialize = function(g = 9.80665) {
      if (!is.numeric(g) || length(g) != 1L || !is.finite(g) || g <= 0) {
        stop("g precisa ser positivo e finito.", call. = FALSE)
      }
      private$g <- g
    },
    calculate = function(altitude_m) {
      if (!is.numeric(altitude_m) || length(altitude_m) != 1L ||
          !is.finite(altitude_m) || altitude_m < -500 || altitude_m > 32000) {
        stop("A altitude da atmosfera precisa estar entre -500 m e 32000 m.", call. = FALSE)
      }
      t0 <- 288.15
      p0 <- 101325
      gas_constant <- 287.05287
      lapse_rate <- -0.0065
      tropopause_m <- 11000
      if (altitude_m <= tropopause_m) {
        temperature <- t0 + lapse_rate * altitude_m
        pressure <- p0 * (temperature / t0)^(-private$g / (lapse_rate * gas_constant))
      } else {
        t11 <- t0 + lapse_rate * tropopause_m
        p11 <- p0 * (t11 / t0)^(-private$g / (lapse_rate * gas_constant))
        if (altitude_m <= 20000) {
          temperature <- t11
          pressure <- p11 * exp(-private$g * (altitude_m - tropopause_m) /
                                  (gas_constant * temperature))
        } else {
          p20 <- p11 * exp(-private$g * (20000 - tropopause_m) /
                             (gas_constant * t11))
          lapse_20_32 <- 0.001
          temperature <- t11 + lapse_20_32 * (altitude_m - 20000)
          pressure <- p20 * (temperature / t11)^(-private$g /
                                                    (lapse_20_32 * gas_constant))
        }
      }
      density <- pressure / (gas_constant * temperature)
      list(
        altitude_m = altitude_m,
        temperature_K = temperature,
        pressure_Pa = pressure,
        density_kg_m3 = density,
        speed_of_sound_m_s = sqrt(1.4 * gas_constant * temperature)
      )
    }
  ),
  private = list(g = NULL)
)
