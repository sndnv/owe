package io.github.sndnv.owe.api.input

import io.github.sndnv.owe.api.entity.EntityId

enum Payload {
  case Core(action: CoreAction)
  case Module(kind: ActionKind, target: Option[EntityId], body: IArray[Byte])
}
