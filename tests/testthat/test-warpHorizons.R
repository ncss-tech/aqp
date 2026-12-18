context("warpHorizons()")


test_that("warping factor", {
  
  s <- quickSPC('p1:AA|Bt1Bt1Bt1|Bt2Bt2B|Bt3|Cr|RRRRR')
  
  # identity
  expect_message(w <- warpHorizons(s))
  expect_true(inherits(w, 'SoilProfileCollection'))
  expect_equal(s[, , .BOTTOM], w[, , .BOTTOM])
  
  w <- warpHorizons(s, fact = 2)
  expect_true(inherits(w, 'SoilProfileCollection'))
  expect_equal(max(w), 280)
  
  w <- warpHorizons(s, fact = 0.5)
  expect_true(inherits(w, 'SoilProfileCollection'))
  expect_equal(max(w), 70)
  
  w <- warpHorizons(s, fact = c(1.3, 0.7, 0.8, 1, 1, 1))
  expect_true(inherits(w, 'SoilProfileCollection'))
  expect_equal(max(w), 133)
  
})

test_that("scaleTo", {
  
  s <- quickSPC('p1:AA|Bt1Bt1Bt1|Bt2Bt2B|Bt3|Cr|RRRRR')
  
  # exact target depth currently impossible due to rounding
  w <- warpHorizons(s, scaleTo = 100, soilDepthFun = estimateSoilDepth)
  expect_true(inherits(w, 'SoilProfileCollection'))
  expect_true(
    abs(estimateSoilDepth(w) - 100) < 2
  )
  
  # exact target depth currently impossible due to rounding
  w <- warpHorizons(s, scaleTo = 100, soilDepthFun = max)
  expect_true(inherits(w, 'SoilProfileCollection'))
  expect_true(
    abs(max(w) - 100) < 2
  )

})

test_that("warping factor is a horizon level attribute", {
  
  s <- quickSPC('p1:AA|Bt1Bt1Bt1|Bt2Bt2B|Bt3|Cr|RRRRR')
  s$wf <- runif(nrow(s), min = 0.5, max = 1.5)
  
  w <- warpHorizons(s, fact = 'wf')
  expect_true(inherits(w, 'SoilProfileCollection'))
})


test_that("iteration over multiple profiles", {
  
  .template <- c(
    'P1:AAA|BwBwBwBw|CCCCCCC|CdCdCdCd',
    'P2:ApAp|AA|E|BhsBhs|Bw1Bw1|CCCCC',
    'P3:A|Bt1Bt1Bt1|Bt2Bt2Bt2|Bt3|Cr|RRRRR',
    'P4:AAAAA|CCC|RRRRRR'
  )
  
  # each horizon label is '10' depth-units (default)
  s <- quickSPC(.template)
  
  # warp horizons by profile, result is a list of SPCs
  w <- warpHorizons(s, scaleTo = 133, soilDepthFun = max)
  
  # there should be 4 profiles in the resulting SPC
  expect_true(length(w) == 4)
  
  # all should be scaled to the same depth
  expect_true(all(profileApply(w, max) == 133))
  
})



