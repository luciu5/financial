test_that("cloning a bank with the same shocks doubles expected cost", {
  risk <- function(scale,markets) calc_portfolio_liquidity(scale*c(100,150),scale*c(90,80),
    c(.3,.4),c(.25,.35),.2,.3,9,12,scale*10,scale*15,scale*120,.04,markets)
  for (m in list(c(1,1),1:2)) {
    a <- risk(1,m); b <- risk(2,m)
    expect_equal(b$expected_liq_penalty,2*a$expected_liq_penalty)
    expect_equal(b$tail_probability,a$tail_probability)
  }
})
