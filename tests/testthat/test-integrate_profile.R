test_that("Integrate_profile() return vpi", {
  expect_s3_class(integrate_profile(example_vp), "vpi")
  expect_s3_class(integrate_profile(c(example_vp,example_vp)), "vpi")
  expect_s3_class(integrate_profile(example_vpts), "vpi")
})

test_that("integrate_profile() returns error on incorrect parameters", {
  expect_error(
    integrate_profile(example_vp, alt_min = 'notANumeric'),
    regexp = 'alt_min is not a number (a length one numeric vector). or alt_min not equal to "antenna"',
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vp, alt_max = 'notANumeric'),
    regexp = "alt_max is not a number (a length one numeric vector).",
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vp, alt_max = c(pi, 4)),
    regexp = "alt_max is not a number (a length one numeric vector).",
    fixed = TRUE
  )
  expect_error(
    integrate_profile(example_vp, alpha = 'notANumeric'),
    regexp = "alpha is not a number (a length one numeric vector).",
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vpts, interval_max = 'notANumeric'),
    regexp = "interval_max is not a number (a length one numeric vector).",
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vpts, interval_replace = 'notANumeric'),
    regexp = "interval_replace is not a number (a length one numeric vector).",
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vp, alt_min = 500, alt_max = 300),
    regexp = "'alt_min' should be smaller than 'alt_max'",
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vp, height_quantile = "a"),
    regexp = "height_quantile is not a number (a length one numeric vector).",
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vp, height_quantile = 2),
    regexp = "height_quantile not less than 1",
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vpts, height_quantile = "a"),
    regexp = "height_quantile is not a number (a length one numeric vector).",
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vpts, height_quantile = 2),
    regexp = "height_quantile not less than 1",
    fixed = TRUE
    )
  expect_error(
    integrate_profile(example_vp, alt_max = 2, alt_min = 3)
    ,
               regexp = "'alt_min' should be smaller than 'alt_max'",
               fixed = TRUE)
  expect_error(integrate_profile(example_vpts, alt_max = 2, alt_min = 3),
               regexp = "'alt_min' should be smaller than 'alt_max'",
               fixed = TRUE)
})

test_that("integrate_profile() returns error on non vp object in list input",{
  expect_error(integrate_profile(x = list(example_vp, example_vpts)),
               regexp = "requires list of vp objects as input",
               fixed = TRUE)
})

test_that("integrate_profile() checks value of interval_max", {
  expect_warning(integrate_profile(example_vpts, interval_max = 1),
                 regexp = "interval_max < median timestep of the time series (300 sec), consider a larger value.",
                 fixed = TRUE)
  expect_warning(integrate_profile(example_vpts, interval_max = 1, interval_replace=10),
                 regexp = "interval_max < median timestep of the time series (300 sec), consider a larger value.",
                 fixed = TRUE)
})

test_that("rotating transect by 180 degrees results in sign flip", {
  expect_equal(integrate_profile(example_vp, alpha=30)$mtr,-integrate_profile(example_vp, alpha=30+180)$mtr)
  expect_equal(integrate_profile(example_vpts, alpha=0)$mt,-integrate_profile(example_vpts, alpha=180)$mt)
})

test_that("vpts and vp height integration are identical", {
  vpi_vp <- subset(integrate_profile(example_vpts)[1,], select = -c(mt, rt))
  vpi_vpts <- subset(integrate_profile(example_vpts[1]), select = -c(mt, rt))
  expect_equal(vpi_vp,vpi_vpts)
})

test_that("integrate_profile() returns clean_mixture quantities when present", {
  # add dummy wind values so that clean_mixture() can run
  vp <- example_vp
  vp$data$u_wind <- seq(-1,-8, length.out=dim(vp)[1])
  vp$data$v_wind <- seq(0,-3, length.out=dim(vp)[1])
  vpts <- example_vpts
  vpts$data$u_wind <- matrix(data=seq(0,10, length.out=dim(vpts)[2]),nrow=dim(vpts)[2],ncol=dim(vpts)[1])
  vpts$data$v_wind <- matrix(data=seq(-2,6, length.out=dim(vpts)[2]),nrow=dim(vpts)[2],ncol=dim(vpts)[1])

  mixture_cols <- c("mixture_vir", "mixture_u", "mixture_v", "mixture_airspeed", "mixture_heading")

  # with keep_mixture=TRUE, integrate_profile output has mixture quantities and f
  vp_clean <- clean_mixture(vp, keep_mixture=TRUE)
  vpts_clean <- clean_mixture(vpts, keep_mixture=TRUE)
  vpi_vp <- integrate_profile(vp_clean)
  vpi_vpts <- integrate_profile(vpts_clean)
  expect_true(all(c(mixture_cols, "f") %in% names(vpi_vp)))
  expect_true(all(c(mixture_cols, "f") %in% names(vpi_vpts)))

  # with keep_mixture=FALSE (default), integrate_profile output has no mixture quantities and no f
  vp_clean_nokeep <- clean_mixture(vp)
  vpts_clean_nokeep <- clean_mixture(vpts)
  expect_false(any(c(mixture_cols, "f") %in% names(integrate_profile(vp_clean_nokeep))))
  expect_false(any(c(mixture_cols, "f") %in% names(integrate_profile(vpts_clean_nokeep))))

  # without clean_mixture at all, output also has no mixture quantities
  expect_false(any(c(mixture_cols, "f") %in% names(integrate_profile(vp))))
  expect_false(any(c(mixture_cols, "f") %in% names(integrate_profile(vpts))))

  # f is a proportion, so always between 0 and 1
  expect_true(all(vpi_vp$f >= 0 & vpi_vp$f <= 1, na.rm = TRUE))
  expect_true(all(vpi_vpts$f >= 0 & vpi_vpts$f <= 1, na.rm = TRUE))

  # mixture_vir is the vertical integral of the original (pre-clean) eta, so
  # it should not depend on slow/fast
  vpts_fastbird <- clean_mixture(vpts, fast=100, slow=0, keep_mixture=TRUE)
  expect_equal(integrate_profile(vpts_fastbird)$mixture_vir, vpi_vpts$mixture_vir)

  # when all reflectivity is assigned to the slow component (f=1 everywhere),
  # the retained (fast) vir integrates to 0
  vpts_allslow <- clean_mixture(vpts, fast=1000, slow=999, keep_mixture=TRUE)
  vpi_allslow <- integrate_profile(vpts_allslow)
  expect_true(all(vpi_allslow$f == 1, na.rm = TRUE))
  expect_equal(max(vpi_allslow$vir, na.rm = TRUE), 0)
})
