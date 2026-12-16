package io.github.sndnv.owe.simulation.tick

enum TickStage {
  case Activation, StartSystems, TerrainUpdate, AfterTerrainSystems, BuildingsUpdate, AfterBuildingsSystems, Motion,
    WalkersUpdate, AfterWalkersSystems, Delivery, Pathing, EndSystems, Events
}
