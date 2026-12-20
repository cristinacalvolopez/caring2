# CARING_BASE_URL: los enlaces de los correos no deben depender de lo que diga el cliente
# (hallazgo 6 del informe de revisión).

test_that("clean_base_url acepta direcciones http(s) y las normaliza", {
  expect_equal(clean_base_url("https://caring.usal.es"), "https://caring.usal.es/")
  expect_equal(clean_base_url("https://caring.usal.es///"), "https://caring.usal.es/")
  expect_equal(clean_base_url("  http://localhost:3838/app  "), "http://localhost:3838/app/")
  expect_equal(clean_base_url("https://uni.es/caring/"), "https://uni.es/caring/")
})

test_that("clean_base_url rechaza lo que no sea una dirección limpia", {
  for (malo in c("", "caring.usal.es", "ftp://caring.usal.es", "javascript:alert(1)",
                 "https://caring.usal.es/?x=1", "https://caring.usal.es/#a", "https://evil.com@caring.usal.es",
                 "https://caring.usal.es:99999999/", "https://caring usal.es/", "https://caring.usal.es/\"onclick=\"x",
                 "https://", "https://-.es/")) {
    expect_null(clean_base_url(malo), info = malo)
  }
  expect_null(clean_base_url(NULL))
})

test_that("caring_config lee CARING_BASE_URL", {
  withr::local_envvar(CARING_BASE_URL = "https://caring.usal.es")
  expect_equal(caring_config()$base_url, "https://caring.usal.es/")
  withr::local_envvar(CARING_BASE_URL = "no es una url")
  expect_equal(caring_config()$base_url, "")                    # inválida: no se usa
  withr::local_envvar(CARING_BASE_URL = NA)
  expect_equal(caring_config()$base_url, "")
})

test_that("con CARING_BASE_URL, la dirección del navegador se ignora", {
  falsa <- list(url_protocol = "https:", url_hostname = "evil.example", url_port = "", url_pathname = "/")
  expect_equal(resolve_base_url("https://caring.usal.es/", falsa), "https://caring.usal.es/")
  # sin la variable, se usa la del navegador (uso local)
  local <- list(url_protocol = "http:", url_hostname = "127.0.0.1", url_port = "3838", url_pathname = "/")
  expect_equal(resolve_base_url("", local), "http://127.0.0.1:3838/")
  expect_equal(resolve_base_url(NULL, falsa), "https://evil.example/")
})

test_that("al arrancar: URL inválida es un error; con SMTP y sin URL, un aviso", {
  withr::local_envvar(CARING_BASE_URL = "https://caring.usal.es:xx/", CARING_MAIL = "console")
  expect_error(check_base_url(caring_config()), "CARING_BASE_URL no es una dirección válida")
  withr::local_envvar(CARING_BASE_URL = NA, CARING_MAIL = "smtp")
  expect_warning(check_base_url(caring_config()), "sin CARING_BASE_URL")
  withr::local_envvar(CARING_MAIL = "console")                   # uso local: sin variable y sin aviso
  expect_no_warning(check_base_url(caring_config()))
  withr::local_envvar(CARING_BASE_URL = "https://caring.usal.es/", CARING_MAIL = "smtp")
  expect_no_warning(check_base_url(caring_config()))
})
