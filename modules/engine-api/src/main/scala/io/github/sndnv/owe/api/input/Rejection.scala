package io.github.sndnv.owe.api.input

import io.github.sndnv.owe.api.text.TextArg
import io.github.sndnv.owe.api.text.TextRef

trait Rejection {
  def text: TextRef
}

object Rejection {
  enum Engine extends Rejection {
    case UnknownSpace, UnknownAction, TargetRequired, TargetNotAllowed, TargetNotAlive, TargetInOtherSpace, DuplicateInput
    case UnknownEntityType, NotPlaceable, NoMap, OrientationNotAllowed, NothingToPlace, NothingToDemolish
    case NothingToUndo, UndoTargetChanged
    case UnknownSlot, SlotNotAllowed, SlotTaken, HasChildren
    case PlacementBlocked(label: String)
    case NoRoute

    override def text: TextRef =
      this match {
        case UnknownSpace            => TextRef(key = "owe.rejection.unknown-space")
        case UnknownAction           => TextRef(key = "owe.rejection.unknown-action")
        case TargetRequired          => TextRef(key = "owe.rejection.target-required")
        case TargetNotAllowed        => TextRef(key = "owe.rejection.target-not-allowed")
        case TargetNotAlive          => TextRef(key = "owe.rejection.target-not-alive")
        case TargetInOtherSpace      => TextRef(key = "owe.rejection.target-in-other-space")
        case DuplicateInput          => TextRef(key = "owe.rejection.duplicate-input")
        case UnknownEntityType       => TextRef(key = "owe.rejection.unknown-entity-type")
        case NotPlaceable            => TextRef(key = "owe.rejection.not-placeable")
        case NoMap                   => TextRef(key = "owe.rejection.no-map")
        case OrientationNotAllowed   => TextRef(key = "owe.rejection.orientation-not-allowed")
        case NothingToPlace          => TextRef(key = "owe.rejection.nothing-to-place")
        case NothingToDemolish       => TextRef(key = "owe.rejection.nothing-to-demolish")
        case NothingToUndo           => TextRef(key = "owe.rejection.nothing-to-undo")
        case UndoTargetChanged       => TextRef(key = "owe.rejection.undo-target-changed")
        case UnknownSlot             => TextRef(key = "owe.rejection.unknown-slot")
        case SlotNotAllowed          => TextRef(key = "owe.rejection.slot-not-allowed")
        case SlotTaken               => TextRef(key = "owe.rejection.slot-taken")
        case HasChildren             => TextRef(key = "owe.rejection.has-children")
        case PlacementBlocked(label) =>
          TextRef(key = "owe.rejection.placement-blocked", args = Vector(TextArg.Text(TextRef(key = s"condition.$label"))))
        case NoRoute => TextRef(key = "owe.rejection.no-route")
      }
  }
}
