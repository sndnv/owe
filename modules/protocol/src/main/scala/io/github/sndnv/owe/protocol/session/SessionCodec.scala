package io.github.sndnv.owe.protocol.session

import scalapb.json4s.Parser
import scalapb.json4s.Printer

import scala.util.Try

object SessionCodec {
  private val printer: Printer = new Printer().includingDefaultValueFields
  private val parser: Parser = new Parser()

  def toJson(message: ClientMessage): String = printer.print(message)

  def toJson(message: ServerMessage): String = printer.print(message)

  def clientFromJson(json: String): Try[ClientMessage] = Try(parser.fromJsonString[ClientMessage](json))

  def serverFromJson(json: String): Try[ServerMessage] = Try(parser.fromJsonString[ServerMessage](json))
}
