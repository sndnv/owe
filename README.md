# owe

Old World Engine: a deterministic simulation engine for city-building games.

## Status

Early development. The engine runs synthetic test scenarios, which can be watched and controlled in a debug web client.

## Requirements

- JDK 25
- sbt 2
- Podman (the quick checks run the debug client's tests with Node in a container)

## Build

```
sbt qa
```

Runs the quick checks: formatting, license check, compilation (warnings are errors), tests and coverage, and benchmark compilation.

```
sbt mutation
```

Runs mutation testing of the simulation core, the engine API and the engine runtime. CI runs both.

## Debug client

```
sbt app/run
```

Starts the engine with a synthetic test scenario and serves the debug client at <http://localhost:8080/>. The simulation starts paused.

Arguments override the settings in [reference.conf](modules/app/src/main/resources/reference.conf), for example another port:

```
sbt "app/run owe.app.server.port=9000"
```

or a scenario with module actions:

```
sbt "app/run owe.app.module.id=testbed-town owe.app.scenario.path=owe/scenarios/testbed-town.save"
```

The server answers only requests addressed to a name in `owe.app.server.allowed-hosts` (`localhost`, `127.0.0.1` and `[::1]` by default); serving the client on another address needs that address's name in the list.

## License

Apache-2.0, see [LICENSE](LICENSE). The repository contains no game assets or data.
