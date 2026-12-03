package io.github.sndnv.owe.api.input

enum Outcome {
  case Accepted
  case Rejected(rejection: Rejection)
}
