package io.github.sndnv.owe.api.entity

import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter

import scala.collection.mutable

abstract class EntityType(val name: String, val phase: Phase) {
  final val typeKey: TypeKey = new TypeKey(name)
  private val declared = mutable.ArrayBuffer.empty[Column]
  private var intBacked = 0
  private var longBacked = 0
  private var booleans = 0

  final def columns: Seq[Column] = declared.toList

  def update(context: EntityContext.Update): WakeRequest

  def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit =
    throw IllegalStateException(
      s"Entity type [$name] does not receive messages but [$message] was sent to [${context.self.value}] by [${source.value}]"
    )

  protected final def intColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfInt =
    declare(new Column.OfInt(typeKey, columnName, nextIntBacked(), writer))

  protected final def fixedColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfFixed =
    declare(new Column.OfFixed(typeKey, columnName, nextIntBacked(), writer))

  protected final def longColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfLong =
    declare(new Column.OfLong(typeKey, columnName, nextLongBacked(), writer))

  protected final def tickColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfTick =
    declare(new Column.OfTick(typeKey, columnName, nextLongBacked(), writer))

  protected final def entityColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfEntityId =
    declare(new Column.OfEntityId(typeKey, columnName, nextLongBacked(), writer))

  protected final def booleanColumn(columnName: String, writer: ColumnWriter = ColumnWriter.Entity): Column.OfBoolean = {
    booleans += 1
    declare(new Column.OfBoolean(typeKey, columnName, booleans - 1, writer))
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
