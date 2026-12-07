# owe

Old World Engine: a deterministic simulation engine for city-building games.

## Status

Early development; nothing is playable yet.

## Requirements

- JDK 25
- sbt 2

## Build

```
sbt validate
```

Runs every check: formatting, license check, compilation (warnings are errors), mutation testing of the simulation core, the engine API and the engine runtime, tests and coverage, and benchmark compilation.

## License

Apache-2.0, see [LICENSE](LICENSE). The repository contains no game assets or data.
