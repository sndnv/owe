package io.github.sndnv.owe.runtime.save

import com.google.protobuf.ByteString
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.protocol.save.Save
import io.github.sndnv.owe.protocol.save.SaveHeader
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings

import java.security.MessageDigest

final class SaveFormat(schemaVersion: Int, migrations: Seq[EngineMigration]) {
  require(schemaVersion > 0, s"Save schema version must be positive but [$schemaVersion] provided")
  migrations.foreach { migration =>
    require(
      migration.fromSchema >= 1 && migration.fromSchema < schemaVersion,
      s"Engine migration from schema [${migration.fromSchema}] is outside of [1, $schemaVersion)"
    )
  }
  require(
    migrations.map(_.fromSchema).distinct.size == migrations.size,
    s"Duplicate engine migrations found: [${migrations.map(_.fromSchema).mkString(", ")}]"
  )

  def write(simulation: Simulation): Array[Byte] = {
    val state = simulation.snapshot()
    val header = SaveHeader(
      engineSchema = schemaVersion,
      engineBehavior = Simulation.BehaviorVersion,
      module = simulation.module.id.value,
      moduleSchema = simulation.module.schemaVersion,
      moduleBehavior = simulation.module.behaviorVersion,
      configHash = SaveFormat.ConfigHash,
      episode = "",
      seed = state.seed
    )
    SaveSections.toSave(header, state).toByteArray
  }

  def read(bytes: Array[Byte], module: GameModule, settings: SimulationSettings): LoadedSave = {
    val save = Save.parseFrom(bytes)
    require(save.header.isDefined, "The save has no header")
    val header = save.getHeader
    require(
      header.engineSchema <= schemaVersion && header.engineBehavior <= Simulation.BehaviorVersion,
      s"The save was written by a newer engine (schema [${header.engineSchema}], behavior [${header.engineBehavior}])"
    )
    require(header.module == module.id.value, s"The save belongs to module [${header.module}], not [${module.id.value}]")
    require(
      header.moduleSchema <= module.schemaVersion && header.moduleBehavior <= module.behaviorVersion,
      s"The save was written by a newer version of module [${header.module}] (schema [${header.moduleSchema}], behavior [${header.moduleBehavior}])"
    )
    val state = SaveSections.toState(
      upgrade(kind = "engine", save, header.engineSchema, schemaVersion, migrations.map(step => step.fromSchema -> step.migrate))
    )
    val entityTypes = upgrade(
      kind = s"module [${module.id.value}]",
      state.entityTypes,
      header.moduleSchema,
      module.schemaVersion,
      module.migrations.map(step => step.fromSchema -> step.migrate)
    )
    LoadedSave(
      simulation = Simulation.restore(module, state.copy(entityTypes = entityTypes), settings),
      header = header,
      behaviorChanged = header.engineBehavior < Simulation.BehaviorVersion ||
        header.moduleBehavior < module.behaviorVersion ||
        header.configHash != SaveFormat.ConfigHash
    )
  }

  private def upgrade[A](kind: String, value: A, from: Int, to: Int, steps: Seq[(Int, A => A)]): A =
    (from until to).foldLeft(value) { (current, schema) =>
      steps.collectFirst { case (`schema`, step) => step } match {
        case Some(step) => step(current)
        case None       => throw IllegalArgumentException(s"No $kind migration from schema [$schema] found")
      }
    }
}

object SaveFormat {
  val SchemaVersion: Int = 1

  val ConfigHash: ByteString = ByteString.copyFrom(MessageDigest.getInstance("SHA-256").digest(Array.emptyByteArray))

  val Current: SaveFormat = SaveFormat(SchemaVersion, migrations = Seq.empty)
}
