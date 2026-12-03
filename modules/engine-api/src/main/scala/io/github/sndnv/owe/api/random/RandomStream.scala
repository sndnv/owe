package io.github.sndnv.owe.api.random

import io.github.sndnv.owe.api.core.Fixed

trait RandomStream {
  def nextInt(bound: Int): Int
  def nextLong(): Long
  def nextBoolean(): Boolean
  def nextFixed(): Fixed
}
