test_that("unused cluster levels do not change clustered inference", {
    fit <- glm(mpg ~ wt, data = mtcars)
    groups <- factor(mtcars$carb, levels = 1:8)
    expected <- GIM(fit, full = FALSE, cluster = droplevels(groups))
    expect_equal(GIM(fit, full = FALSE, cluster = groups), expected)
})
