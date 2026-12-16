# List models available to a chat provider

List models available to a chat provider

## Usage

``` r
availableModels(provider = "openai")
```

## Arguments

- provider:

  One of `"openai"`, `"anthropic"` or `"ollama"`.

## Value

A character vector of model IDs.

## Details

Set `OPENAI_API_KEY` or `ANTHROPIC_API_KEY` for the corresponding
service. Ollama uses `OLLAMA_BASE_URL` (default
`http://localhost:11434`).
