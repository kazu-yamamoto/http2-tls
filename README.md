<p align="center">
  <img src="docs/images/http2-tls.svg" alt="http2-tls logo" height="160">
</p>

![GitHub Actions status](https://github.com/kazu-yamamoto/http2-tls/workflows/Haskell%20CI/badge.svg)

## Library for HTTP/2 over TLS

This package runs [http2](https://github.com/kazu-yamamoto/http2) over [tls](https://github.com/haskell-tls/hs-tls), for both clients and servers. HTTP/2 over plain TCP is also provided.

- `Network.HTTP2.TLS.Client` for clients
- `Network.HTTP2.TLS.Server` for servers
