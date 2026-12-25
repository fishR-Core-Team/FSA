test_that("confint() methods use 'level=' like 'conf.level='",{
  same <- function(object,...)
    expect_equal(confint(object,...,level=0.5),
                 confint(object,...,conf.level=0.5))

  cr <- chapmanRobson(1:5,c(30,25,18,12,8))
  same(cr)

  d <- depletion(c(50,40,30,20,12),rep(10,5),method="Leslie")
  same(d)
  same(d,"lm")

  same(mrClosed(M=346,n=184,m=49))

  mr2 <- mrClosed(n=c(12,20,25,30),m=c(0,3,7,11),R=c(12,17,18,19),
                  method="Schnabel")
  same(mr2)

  set.seed(1)
  nb <- structure(list(coefboot=matrix(stats::rnorm(200),ncol=2,
                                       dimnames=list(NULL,c("a","b")))),
                  class="nlsBoot")
  same(nb)

  skip_if_not_installed("car")
  bt <- car::Boot(stats::lm(mpg~wt,data=datasets::mtcars),R=99)
  # called directly because 'car' registers its own 'confint.boot' when loaded
  expect_equal(FSA:::confint.boot(bt,type="perc",level=0.5),
               FSA:::confint.boot(bt,type="perc",conf.level=0.5))
})
