## 0.1.0

- Initial release of the `ignav` OCaml client library.
- Typed request builders, JSON codecs, and response models for all 7 Ignav API endpoints (`health`, `airports`, `one-way`, `round-trip`, `search`, `cheapest-dates`, and `booking-links`).
- Normalized error envelope parsing with retryability helpers.
- Transport-agnostic `Ignav.Make (Http : Ignav.HTTP_CLIENT)` functor and pure `Ignav.Request` builders.
