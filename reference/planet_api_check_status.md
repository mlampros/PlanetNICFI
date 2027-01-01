# Check the HTTP status of a response of the Planet Mosaics API

Check the HTTP status of a response of the Planet Mosaics API

## Usage

``` r
planet_api_check_status(status_code, url)
```

## Arguments

- status_code:

  an integer specifying the HTTP status code of the response

- url:

  a character string specifying the requested URL. Everything after the
  question mark (which can include the API key) is not shown in the
  error message

## Value

it doesn't return a value. It gives an error if the status code is 400
or higher
