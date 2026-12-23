test_that("clustered Gaussian standard errors agree with cluster score sums", {
    group <- rep(1:4, each = 3)
    x <- 1:12
    y <- c(2, 5, 3, 7, 8, 4, 5, 9, 10, 8, 11, 14)
    for (w in list(rep(1, 12), rep(c(1, 2, 4), 4))) {
        fit <- glm(y ~ x, weights = w)
        X <- model.matrix(fit)
        scores <- rowsum(X * (w * (y - fitted(fit))), group)
        inverse <- solve(crossprod(X, w * X))
        correction <- (4 / 3) * (11 / 10)
        V <- correction * inverse %*% crossprod(scores) %*% inverse

        result <- GIM(fit, full = FALSE, cluster = group)
        expect_equal(result$Coefficients[, "Robust Std. Err."], sqrt(diag(V)))
    }
})
