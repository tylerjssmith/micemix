test_that('check_weights stops correctly', {
    obj = list(analyses = list(
        list(pos.weights = NULL, neg.weights = NULL)))
    expect_error(.check_weights(obj,
        'must contain pos\\.weights and neg\\.weights (which'))

    obj = list(analyses = list(
        list(pos.weights = c(0.25,0.25,0.5), neg.weights = NULL)))
    expect_error(.check_weights(obj,
        'must contain pos\\.weights and neg\\.weights (which'))

    obj = list(analyses = list(
        list(pos.weights = NULL, neg.weights = c(0.25,0.25,0.5))))
    expect_error(.check_weights(obj,
        'must contain pos\\.weights and neg\\.weights (which'))
})


test_that('check_weights silently passes valid input', {
    obj = list(analyses = list(
        list(pos.weights = c(0.25,0.25,0.5), neg.weights = c(0.25,0.25,0.5))))
    expect_equal(.check_weights(obj), list(TRUE, TRUE))
})
