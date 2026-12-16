# owe

Old World Engine: a deterministic simulation engine for city-building games.

## Status

Early development; nothing is playable yet.

## Requirements

- JDK 25
- sbt 2

## Build

```
sbt qa
```

Runs the quick checks: formatting, license check, compilation (warnings are errors), tests and coverage, and benchmark compilation.

```
sbt mutation
```

Runs mutation testing of the simulation core, the engine API and the engine runtime. CI runs both.

## License

Apache-2.0, see [LICENSE](LICENSE). The repository contains no game assets or data.
