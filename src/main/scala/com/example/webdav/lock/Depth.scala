package com.example.webdav.lock

enum Depth:
  case Zero, One, Infinity

  def render: String = this match
    case Zero     => "0"
    case One      => "1"
    case Infinity => "infinity"

object Depth:
  def parse(raw: String): Option[Depth] = raw.trim.toLowerCase match
    case "0"        => Some(Depth.Zero)
    case "1"        => Some(Depth.One)
    case "infinity" => Some(Depth.Infinity)
    case _          => None
