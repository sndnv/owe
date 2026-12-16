package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView

object Crates {
  abstract class Module(schema: Int, behavior: Int, steps: Seq[ModuleMigration]) extends GameModule {
    override val id: ModuleId = ModuleId("crates")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = schema
    override val behaviorVersion: Int = behavior
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq.empty
    override val costProfiles: Seq[CostProfile] = Seq.empty
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings.Disabled
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq.empty
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq.empty
    override val migrations: Seq[ModuleMigration] = steps
  }

  abstract class Idle(typeName: String) extends EntityType(typeName, Phase.Buildings) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  final class Version1 extends Module(schema = 1, behavior = 1, steps = Seq.empty) {
    object Crate extends Idle(typeName = "crates.crate") {
      val count: Column.OfInt = intColumn("count")
      val owner: Column.OfEntityId = entityColumn("owner")
    }

    override val entityTypes: Seq[EntityType] = Seq(Crate)

    override def initialize(context: SystemView.Setup): Unit = {
      val first = context.spawn(Crate, WakeRequest.Never)(_.set(Crate.count, 0))
      Seq(4, 7).foreach { count =>
        context.spawn(Crate, WakeRequest.Never) { crate =>
          crate.set(Crate.count, count)
          crate.set(Crate.owner, first)
        }: Unit
      }
    }
  }

  final class Version2(schema: Int = 2, behavior: Int = 1, steps: Seq[ModuleMigration] = Seq(Widen))
      extends Module(schema = schema, behavior = behavior, steps = steps) {
    object Crate extends Idle(typeName = "crates.crate") {
      val amount: Column.OfLong = longColumn("amount")
      val owner: Column.OfEntityId = entityColumn("owner")
      val closed: Column.OfBoolean = booleanColumn("closed")
    }

    object Pallet extends Idle(typeName = "crates.pallet") {
      val load: Column.OfInt = intColumn("load")
    }

    override val entityTypes: Seq[EntityType] = Seq(Crate, Pallet)

    override def initialize(context: SystemView.Setup): Unit = ()
  }

  object Widen extends ModuleMigration {
    override val fromSchema: Int = 1

    override def migrate(entityTypes: Vector[EntityTypeState]): Vector[EntityTypeState] =
      entityTypes.map { entityType =>
        entityType.copy(columns = entityType.columns.flatMap {
          case ColumnState.IntValues("count", values) =>
            Vector(ColumnState.LongValues("amount", values.map(_.toLong)), ColumnState.BooleanValues("closed", values.map(_ > 0)))
          case other => Vector(other)
        })
      }
  }
}
