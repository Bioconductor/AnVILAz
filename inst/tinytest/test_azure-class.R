expect_stdout(
    show(azure()), pattern = "class: azure\nplatform: AnVIL on Azure",
    fixed = TRUE, info = "show() method identifies the platform"
)
