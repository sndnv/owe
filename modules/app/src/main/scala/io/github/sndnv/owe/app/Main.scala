package io.github.sndnv.owe.app

import com.typesafe.config.Config
import com.typesafe.config.ConfigFactory

object Main {
  def main(args: Array[String]): Unit = launch(args.toVector): Unit

  def launch(args: Vector[String]): Application = {
    val application = Application(AppSettings(config(args).getConfig("owe.app")))
    application.start()
    application
  }

  def config(args: Vector[String]): Config =
    ConfigFactory.load(
      Main.getClass.getClassLoader,
      args.foldLeft(ConfigFactory.empty())((current, argument) => ConfigFactory.parseString(argument).withFallback(current))
    )
}
