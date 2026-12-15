package cereal

import scala.util.{Try, Failure, Success}

type ValueObject = Map[String, Value]
type ValueList = List[Value]

enum Value:
  case Str(value: String)
  case Num(value: Double)
  case Bool(value: Boolean)
  case Null
  case List(values: ValueList)
  case Obj(values: ValueObject)

  override def toString(): String = this match
    case Str(value)   => s"\"$value\""
    case Num(value)   => value.toString
    case Bool(value)  => value.toString
    case List(values) => "[" + values.map(_.toString).mkString(", ") + "]"
    case Obj(values)  =>
      "{" + values
        .map((key, value) => s"\"$key\" = ${value.toString}")
        .mkString(", ") + "}"
    case Null => "null"

  def asPrimitiveString: Try[String] = this match
    case Str(value)  => Success(value)
    case Num(value)  => Success(value.toString)
    case Bool(value) => Success(value.toString)
    case Null        => Success("null")
    case List(_)     =>
      Failure(RuntimeException("List cannot be displayed as primitive string"))
    case Obj(_) =>
      Failure(RuntimeException("Obj cannot be displayed as primitive string"))

  def tryAsStringable: Try[String] = this match
    case Str(value)  => Success(value)
    case Num(value)  => Success(value.toString)
    case Bool(value) => Success(value.toString)
    case Null        => Success("null")
    case List(_)     =>
      Failure(
        RuntimeException("List cannot be displayed as Stringable string")
      )
    case Obj(_) =>
      Failure(RuntimeException("Obj cannot be displayed as Stringable string"))

  def tryAsStr: Try[String] = this match
    case Str(value) => Success(value)
    case _          =>
      Failure(RuntimeException(".tryAsStr can only be called on .Str values"))

  def tryAsNum: Try[Double] = this match
    case Num(value) => Success(value)
    case _          =>
      Failure(RuntimeException(".tryAsNum can only be called on .Num values"))

  def tryAsBool: Try[Boolean] = this match
    case Bool(value) => Success(value)
    case _           =>
      Failure(RuntimeException(".tryAsBool can only be called on .Bool values"))

  def tryAsNull: Try[Unit] = this match
    case Null => Success(())
    case _    =>
      Failure(RuntimeException(".tryAsNull can only be called on .Null values"))

  def tryAsList: Try[ValueList] = this match
    case List(values) => Success(values)
    case _            =>
      Failure(RuntimeException(".tryAsList can only be called on .List values"))

  def tryAsObj: Try[ValueObject] = this match
    case Obj(values) => Success(values)
    case _           =>
      Failure(RuntimeException(".tryAsObj can only be called on .Obj values"))

  def keys: Try[Iterable[String]] = this match
    case Obj(values) => Success(values.keys)
    case _           =>
      Failure(RuntimeException(".keys can only be called on .Obj types"))

  def getKey(key: String): Try[Value] = this match
    case Obj(values) => Success(values(key))
    case _           =>
      Failure(
        RuntimeException(".getKey(String) can only be called on .Obj values")
      )

object Value:
  def fromString(s: String): Value =
    if s == "true" then return Value.Bool(true)
    if s == "false" then return Value.Bool(false)
    if s == "null" then return Value.Null

    s.toDoubleOption.map(Value.Num(_)).getOrElse(Value.Str(s))
