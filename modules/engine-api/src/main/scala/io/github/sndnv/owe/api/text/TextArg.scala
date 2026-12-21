package io.github.sndnv.owe.api.text

import io.github.sndnv.owe.api.core.Fixed

enum TextArg {
  case Number(value: Long)
  case Decimal(value: Fixed)
  case Text(value: TextRef)
}
