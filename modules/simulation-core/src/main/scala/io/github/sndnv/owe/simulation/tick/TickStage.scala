package io.github.sndnv.owe.simulation.tick

enum TickStage {
  case Activation, StartSystems, TerrainUpdate, AfterTerrainSystems, BuildingsUpdate, AfterBuildingsSystems, WalkersUpdate,
    AfterWalkersSystems, Delivery, EndSystems, Events
}
