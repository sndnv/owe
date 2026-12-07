package io.github.sndnv.owe.runtime.config

import com.typesafe.config.Config
import com.typesafe.config.ConfigFactory
import com.typesafe.config.ConfigResolveOptions
import io.github.sndnv.owe.api.module.ModuleFactory

import scala.jdk.CollectionConverters.*

object ModuleLoader {
  def load(factory: ModuleFactory, overrides: Seq[String]): LoadedModule = {
    val id = factory.id.value
    val defaults = ConfigFactory.parseResources(factory.getClass.getClassLoader, s"$id.conf")
    val parsed = overrides.map(ConfigFactory.parseString)
    (defaults +: parsed).foreach(requireRoot(id, _))
    val config = parsed
      .foldLeft(defaults)((current, overriding) => overriding.withFallback(current))
      .resolve(ConfigResolveOptions.noSystem())
    val subtree = if (config.hasPath(id)) config.getConfig(id) else ConfigFactory.empty()
    val module = factory.create(subtree)
    require(module.id == factory.id, s"Factory [$id] created module [${module.id.value}]")
    LoadedModule(module, ConfigHash.of(subtree))
  }

  private def requireRoot(id: String, config: Config): Unit = {
    val others = config.root.keySet.asScala.toVector.sorted.filterNot(_ == id)
    require(others.isEmpty, s"Config of module [$id] must only have the root key [$id] but [${others.mkString(", ")}] found")
  }
}
