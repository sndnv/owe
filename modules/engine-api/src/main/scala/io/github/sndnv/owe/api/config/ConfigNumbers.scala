package io.github.sndnv.owe.api.config

import com.typesafe.config.Config

import scala.jdk.CollectionConverters.*

object ConfigNumbers {
  def int(config: Config, path: String): Int =
    exact(path = path, text = config.getString(path), min = Int.MinValue.toLong, max = Int.MaxValue.toLong)(_.toIntOption)

  def long(config: Config, path: String): Long =
    exact(path = path, text = config.getString(path), min = Long.MinValue, max = Long.MaxValue)(_.toLongOption)

  def ints(config: Config, path: String): Vector[Int] =
    config
      .getStringList(path)
      .asScala
      .toVector
      .map(text => exact(path = path, text = text, min = Int.MinValue.toLong, max = Int.MaxValue.toLong)(_.toIntOption))

  private def exact[A](path: String, text: String, min: Long, max: Long)(parse: String => Option[A]): A =
    parse(text).getOrElse(
      throw IllegalArgumentException(s"Config value [$path] must be an integer in [$min, $max] but [$text] provided")
    )
}
