package io.github.sndnv.owe.api.input

import io.github.sndnv.owe.api.text.TextArg
import io.github.sndnv.owe.api.text.TextRef
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RejectionSpec extends AnyFlatSpec with Matchers {
  "An engine rejection" should "have a text under the engine's rejection keys" in {
    Seq(
      Rejection.Engine.UnknownSpace,
      Rejection.Engine.UnknownAction,
      Rejection.Engine.TargetRequired,
      Rejection.Engine.TargetNotAllowed,
      Rejection.Engine.TargetNotAlive,
      Rejection.Engine.TargetInOtherSpace,
      Rejection.Engine.DuplicateInput,
      Rejection.Engine.UnknownEntityType,
      Rejection.Engine.NotPlaceable,
      Rejection.Engine.NoMap,
      Rejection.Engine.OrientationNotAllowed,
      Rejection.Engine.NothingToPlace,
      Rejection.Engine.NothingToDemolish,
      Rejection.Engine.NothingToUndo,
      Rejection.Engine.UndoTargetChanged,
      Rejection.Engine.UnknownSlot,
      Rejection.Engine.SlotNotAllowed,
      Rejection.Engine.SlotTaken,
      Rejection.Engine.HasChildren,
      Rejection.Engine.NoRoute
    ).map(_.text) shouldBe Seq(
      "unknown-space",
      "unknown-action",
      "target-required",
      "target-not-allowed",
      "target-not-alive",
      "target-in-other-space",
      "duplicate-input",
      "unknown-entity-type",
      "not-placeable",
      "no-map",
      "orientation-not-allowed",
      "nothing-to-place",
      "nothing-to-demolish",
      "nothing-to-undo",
      "undo-target-changed",
      "unknown-slot",
      "slot-not-allowed",
      "slot-taken",
      "has-children",
      "no-route"
    ).map(name => TextRef(key = s"owe.rejection.$name"))
  }

  it should "name the failed condition of a blocked placement" in {
    Rejection.Engine.PlacementBlocked("road-access").text shouldBe TextRef(
      key = "owe.rejection.placement-blocked",
      args = Vector(TextArg.Text(TextRef(key = "condition.road-access")))
    )
  }
}
