package cereal.backend

import cereal.SerializationBackend
import scala.util.Try
import cereal.Value

object UJsonBackend extends SerializationBackend:
  override def deserialize(input: String): Try[Value] =
    Try(ujson.read(input)).map(fromUJsonValue)

  override def serialize(input: Value): Try[String] =
    Try(ujson.write(toUJsonValue(input)))

  private def fromUJsonValue(v: ujson.Value): Value = v match
    case ujson.Str(s) => Value.Str(s) // Replace with your exact Value cases
    case ujson.Num(n) =>
      Value.Num(n) // (e.g. Value.Float(n) or Value.Int/Double)
    case ujson.Bool(b)  => Value.Bool(b)
    case ujson.Null     => Value.Null
    case ujson.Arr(arr) => Value.List(arr.map(fromUJsonValue).toList)
    case ujson.Obj(obj) => Value.Obj(obj.view.mapValues(fromUJsonValue).toMap)

  private def toUJsonValue(v: Value): ujson.Value = v match
    case Value.Str(s)     => ujson.Str(s)
    case Value.Num(n)     => ujson.Num(n)
    case Value.Bool(b)    => ujson.Bool(b)
    case Value.Null       => ujson.Null
    case Value.List(list) => ujson.Arr.from(list.map(toUJsonValue))
    case Value.Obj(obj)   => ujson.Obj.from(obj.view.mapValues(toUJsonValue))
