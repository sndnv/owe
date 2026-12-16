package io.github.sndnv.owe.api.entity

import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.placement.Placement

import scala.collection.mutable

abstract class EntityType(
  val name: String,
  val phase: Phase,
  val placement: Option[Placement] = None,
  val movement: Option[Movement] = None
) {
  require(
    movement.isEmpty || phase == Phase.Walkers,
    s"Entity type [$name] moves, so it must be updated in the [${Phase.Walkers}] phase, not in [$phase]"
  )
  require(movement.isEmpty || placement.isEmpty, s"Entity type [$name] moves, so it cannot be placed")

  final val typeKey: TypeKey = new TypeKey(name)
  private val declared = mutable.ArrayBuffer.empty[Column]
  private var intBacked = 0
  private var longBacked = 0
  private var booleans = 0

  final val engineColumns: Option[EntityType.EngineColumns] = placement.map { _ =>
    EntityType.EngineColumns(
      origin = intColumn("owe.origin", ColumnWriter.Engine),
      orientation = intColumn("owe.orientation", ColumnWriter.Engine),
      variant = intColumn("owe.variant", ColumnWriter.Engine),
      faction = intColumn("owe.faction", ColumnWriter.Engine),
      parent = entityColumn("owe.parent", ColumnWriter.Engine),
      slot = intColumn("owe.slot", ColumnWriter.Engine)
    )
  }

  final def columns: Seq[Column] = declared.toList

  def update(context: EntityContext.Update): WakeRequest

  def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit =
    throw IllegalStateException(
      s"Entity type [$name] does not receive messages but [$message] was sent to [${context.self.value}] by [${source.value}]"
    )

  protected final def intColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfInt =
    declare(new Column.OfInt(owner = typeKey, name = columnName, position = nextIntBacked(), writer = writer))

  protected final def fixedColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfFixed =
    declare(new Column.OfFixed(owner = typeKey, name = columnName, position = nextIntBacked(), writer = writer))

  protected final def longColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfLong =
    declare(new Column.OfLong(owner = typeKey, name = columnName, position = nextLongBacked(), writer = writer))

  protected final def tickColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfTick =
    declare(new Column.OfTick(owner = typeKey, name = columnName, position = nextLongBacked(), writer = writer))

  protected final def entityColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfEntityId =
    declare(new Column.OfEntityId(owner = typeKey, name = columnName, position = nextLongBacked(), writer = writer))

  protected final def booleanColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfBoolean = {
    booleans += 1
    declare(new Column.OfBoolean(owner = typeKey, name = columnName, position = booleans - 1, writer = writer))
  }

  private def declare[C <: Column](column: C): C = {
    declared += column
    column
  }

  private def nextIntBacked(): Int = {
    intBacked += 1
    intBacked - 1
  }

  private def nextLongBacked(): Int = {
    longBacked += 1
    longBacked - 1
  }
}

object EntityType {
  final case class EngineColumns(
    origin: Column.OfInt,
    orientation: Column.OfInt,
    variant: Column.OfInt,
    faction: Column.OfInt,
    parent: Column.OfEntityId,
    slot: Column.OfInt
  ) {
    def all: Seq[Column] = Seq(origin, orientation, variant, faction, parent, slot)
  }
}
