#' Phytochrome photoconversion rates
#'
#' Compute rate constants \eqn{k_1} for Pr -> Pfr; \eqn{k_2} for Pfr -> Pr;
#' and photoconversion rate \eqn{\nu = k_1 + k_2} for Type I Phytochrome
#' (now known as phytochrome A).
#'
#' @details The photoequilibrium \eqn{P_{fr}:P_{tot}} computed with method
#'   \code{\link{Pfr_Ptot}()} describes the relative abundance of \eqn{P_{fr}}
#'   brought by the balance between the opposing rates \eqn{k_1} and \eqn{k_2}.
#'   In contrast, \eqn{k_1} and \eqn{k_2} describe the reaction rates
#'   themselves. The photoconversion rate \eqn{\nu} is dependent on irradiance
#'   in addition to dependent on the shape of the light spectrum. While the
#'   phytochrome-mediated low fluence response (LFR) is considered dependent on
#'   the photoequilibrium \eqn{P_{fr}:P_{tot}}, the phytochrome-mediated high
#'   irradiance response (HIR) is considered to be dependent on the phytochrome
#'   photoconversion rate \eqn{\nu}. The model used here is assumed to
#'   inform only about HIR-dependent responses mediated by phytochrome A.
#'
#'   \strong{The computation is based on the \emph{in vitro} properties of the
#'   photoreceptor molecule, and ignores that the light spectrum "seen" by
#'   these molecules \emph{in vivo} inside a leaf or other plants' organs
#'   differs from the spectrum of the light incident on a plant or its parts.}
#'
#'   Method \code{Phy_photoconversion()} is a wrapper that combines scaling of
#'   spectral data with computation of reactions rates, using
#'   \code{\link[photobiology]{fscale}()} and
#'   \code{\link{Phy_reaction_rates}()}.
#'
#' @inheritParams photobiology::fscale
#' @param value.returned character vector with members \code{"nu"}, \code{"k1"},
#'   \code{"k2"}, or \code{"all"}. Return of list of components only
#'   implemented for individual spectra.
#' @param return.tb logical If \code{TRUE} force return of a data frame for a
#'   single spectrum, to match the returned class for collections of spectra.
#' @param attr2tb character vector, see
#'   \code{\link[photobiology]{add_attr2tb}()} the syntax for \code{attr2tb}
#'   passed as is to formal parameter \code{col.names}.
#' @param idx character Name of the column with the names of the members of the
#'   collection of spectra.
#' @param .parallel	if TRUE, apply function in parallel, using parallel backend
#'   provided by foreach
#' @param .paropts a list of additional options passed into the foreach function
#'   when parallel computation is enabled. This is important if (for example)
#'   your code relies on external data or packages: use the .export and
#'   .packages arguments to supply them so that all cluster nodes have the
#'   correct environment set up for computing.
#' @param ... Additional named arguments passed in the call of the function
#'   named as argument for \code{f}.
#' @param na.rm logical. If \code{TRUE} \code{link[stats]{na.omit}} is first
#'   called on \code{x}.
#'
#' @return a named list of three numeric values giving the photoconversion rate
#'   (\eqn{\nu}) and reaction rates (\eqn{k_1}, \eqn{k_2}), or a subset of
#'   them, by default \eqn{\nu} is returned as a numeric value.
#'
#' @export
#'
#' @inherit Phy_reaction_rates references
#'
#' @seealso \code{\link{Phy_reaction_rates}()} that implements the computations.
#'
#' @family phytochrome-related functions and data
#'
#' @examples
#' Phy_photoconversion(sun.spct)
#' Phy_photoconversion(sun.spct, value.returned = "all")
#' Phy_photoconversion(sun.spct,
#'                     target = 1500e-6) # umol m-2 s-1 total irradiance
#' Phy_photoconversion(sun.spct,
#'                     target = 1500e-6,
#'                     w.band = photobiologyWavebands::PAR()) # umol m-2 s-1 PAR irradiance
#' Phy_photoconversion(sun.spct,
#'                     attr2tb = c("when.measured", "lat", "lon"))
#'
#' Phy_photoconversion(sun_evening.spct)
#' Phy_photoconversion(sun_evening.spct, value.returned = "k1")
#' Phy_photoconversion(sun_evening.spct,
#'                     attr2tb = c("when.measured", "lat", "lon"))
#' Phy_photoconversion(sun_evening.spct,)
#' Phy_photoconversion(sun.spct, f = q_irrad, w.band = PAR())
#'
#' Phy_photoconversion(sun_evening.mspct)
#'
Phy_photoconversion <- function(x, ...) UseMethod("Phy_photoconversion")

#' @rdname Phy_photoconversion
#'
#' @export
#'
Phy_photoconversion.default <- function(x, ...) {
  warning("'Phy_photoconversion' is not defined for objects of class ", class(x)[1])
  return(NA_real_)
}

#' @rdname Phy_photoconversion
#'
#' @export
#'
Phy_photoconversion.source_spct <-
  function(x,
           return.tb = !is.null(attr2tb),
           attr2tb = NULL,
           range = NULL,
           target = 100e-6,
           f = photobiology::q_irrad,
           value.returned = "nu",
           ...,
           na.rm = FALSE) {
    if (value.returned[1] == "all") {
      value.returned <- c("k1", "k2", "nu")
    }
    if (return.tb || getMultipleWl(x) > 1L) {
      Phy_photoconversion(x = photobiology::subset2mspct(x),
                          return.tb = TRUE,
                          attr2tb = attr2tb,
                          value.returned = value.returned,
                          ...)
    } else {
      if (na.rm) {
        x <- stats::na.omit(x)
      }
      if (is.null(target)) {
        x <- e2q(x, action = "replace")
      } else {
        x <- photobiology::fscale(x,
                                  range = range,
                                  f = f,
                                  target = target,
                                  unit.out = "photon",
                                  set.scaled = FALSE,
                                  ...)
      }
      y <- trim_spct(x, range = c(300, 770))
      z <- with(y, Phy_reaction_rates(w.length = w.length,
                                      s.irrad = s.q.irrad,
                                      unit.in = "photon"))

      if (length(value.returned) == 1) {
        z[[value.returned]]
      } else if (all(value.returned %in% c("nu", "k1", "k2"))) {
        z[value.returned]
      } else {
        warning("Invalid 'value.returned' argument! Using \"all\"")
        z
      }
    }
  }

#' @rdname Phy_photoconversion
#'
#' @export
#'
Phy_photoconversion.source_mspct <-
  function(x,
           return.tb = TRUE,
           attr2tb = NULL,
           range = NULL,
           f = photobiology::q_irrad,
           target = 100e-6,
           value.returned = "nu",
           ...,
           na.rm = FALSE,
           idx = "spct.idx",
           .parallel = FALSE,
           .paropts = NULL) {

    if (!return.tb & !is.null(attr2tb)) {
      warning("Overriding 'return.tb = FALSE' as '!is.null(attr2tb)'!")
    }
    if (value.returned[1] == "all") {
      value.returned <- c("k1", "k2", "nu")
    }

    x <-
      subset2mspct(x = x) # expand long form spectra within collection

    z <-
      photobiology::msdply(
        mspct = x,
        .fun = Phy_photoconversion,
        range = range,
        f = f,
        target = target,
        return.tb = FALSE, # avoid infinite recursion!
        ...,
        value.returned = value.returned,
        idx = idx,
        col.names = value.returned,
        .parallel = .parallel,
        .paropts = .paropts
      )

    if (return.tb || !is.null(attr2tb)) {
      photobiology::add_attr2tb(tb = z,
                                mspct = x,
                                col.names = attr2tb,
                                idx = idx)
    } else {
      z[value.returned]
    }
  }
