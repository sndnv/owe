package io.github.sndnv.owe.api.input

trait Rejection

object Rejection {
  enum Engine extends Rejection {
    case UnknownSpace, UnknownAction, TargetRequired, TargetNotAllowed, TargetNotAlive, TargetInOtherSpace, DuplicateInput
    case UnknownEntityType, NotPlaceable, NoMap, OrientationNotAllowed, NothingToPlace, NothingToDemolish
    case NothingToUndo, UndoTargetChanged
    case UnknownSlot, SlotNotAllowed, SlotTaken, HasChildren
    case PlacementBlocked(label: String)
    case NoRoute
  }
}
