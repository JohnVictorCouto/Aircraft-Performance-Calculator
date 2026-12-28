library(R6)

Aerodynamics <- R6Class(
  "Aerodynamics",
  public = list(
    initialize = function(wing_area_m2, cl_zero, cl_alpha_per_rad, cl_max,
                          cd_zero, induced_drag_factor) {
      values <- list(wing_area_m2 = wing_area_m2, cl_zero = cl_zero,
                     cl_alpha_per_rad = cl_alpha_per_rad, cl_max = cl_max,
                     cd_zero = cd_zero, induced_drag_factor = induced_drag_factor)
      for (name in names(values)) {
        value <- values[[name]]
        if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value < 0) {
          stop(sprintf("%s precisa ser um escalar finito nao negativo.", name), call. = FALSE)
        }
      }
      if (wing_area_m2 == 0 || cl_max == 0 || cd_zero == 0) {
        stop("Area, CL maximo e CD zero precisam ser positivos.", call. = FALSE)
      }
      private$wing_area_m2 <- wing_area_m2
      private$cl_zero <- cl_zero
      private$cl_alpha_per_rad <- cl_alpha_per_rad
      private$cl_max <- cl_max
      private$cd_zero <- cd_zero
      private$induced_drag_factor <- induced_drag_factor
    },
    calculate = function(velocity_m_s, density_kg_m3, angle_of_attack_rad) {
      values <- c(velocity_m_s, density_kg_m3, angle_of_attack_rad)
      if (any(!is.finite(values)) || velocity_m_s < 0 || density_kg_m3 <= 0 ||
          abs(angle_of_attack_rad) > pi / 2) {
        stop("Estado aerodinamico invalido.", call. = FALSE)
      }
      raw_cl <- private$cl_zero + private$cl_alpha_per_rad * angle_of_attack_rad
      cl <- max(-private$cl_max, min(private$cl_max, raw_cl))
      stalled <- abs(raw_cl) > private$cl_max
      cd <- private$cd_zero + private$induced_drag_factor * cl^2
      dynamic_pressure <- 0.5 * density_kg_m3 * velocity_m_s^2
      list(
        dynamic_pressure_Pa = dynamic_pressure,
        cl = cl,
        cd = cd,
        lift_N = dynamic_pressure * private$wing_area_m2 * cl,
        drag_N = dynamic_pressure * private$wing_area_m2 * cd,
        stalled = stalled
      )
    },
    get_wing_area = function() private$wing_area_m2,
    get_cl_zero = function() private$cl_zero,
    get_cl_alpha = function() private$cl_alpha_per_rad,
    get_cl_max = function() private$cl_max,
    get_cd_zero = function() private$cd_zero,
    get_induced_drag_factor = function() private$induced_drag_factor
  ),
  private = list(
    wing_area_m2 = NULL,
    cl_zero = NULL,
    cl_alpha_per_rad = NULL,
    cl_max = NULL,
    cd_zero = NULL,
    induced_drag_factor = NULL
  )
)
