package cereal

import scala.util.Try
import scala.util.Success

trait Serializable[S]:
  extension (s: S) def serialize: Value
  def deserialize(value: Value): Try[S]

object Serializable:
  def deserialize[S](value: Value)(using s: Serializable[S]): Try[S] =
    s.deserialize(value)

  extension [S: Serializable](s: S)
    def serializeWith(backend: SerializationBackend): Try[String] =
      backend.serialize(s.serialize)

  def deserializeWith[S: Serializable](
      input: String,
      backend: SerializationBackend
  ): Try[S] =
    backend.deserialize(input).flatMap(deserialize[S])

// standard implementations of Serializable
given Serializable[Value] with
  extension (s: Value) def serialize: Value = s
  def deserialize(value: Value): Try[Value] = Success(value)

case class Stringable(val value: String)
given Serializable[Stringable] with
  extension (s: Stringable) def serialize: Value = Value.Str(s.value)
  def deserialize(value: Value): Try[Stringable] = value.tryAsStringable.map(Stringable(_))

given Serializable[String] with
  extension (s: String) def serialize: Value = Value.Str(s)
  def deserialize(value: Value): Try[String] = value.tryAsStr

given Serializable[Double] with
  extension (d: Double) def serialize: Value = Value.Num(d)
  def deserialize(value: Value): Try[Double] = value.tryAsNum

given Serializable[Int] with
  extension (i: Int) def serialize: Value = Value.Num(i.toDouble)
  def deserialize(value: Value): Try[Int] =
    value.tryAsNum
      .flatMap(d => Try(BigDecimal.valueOf(d).toIntExact))

given Serializable[Boolean] with
  extension (b: Boolean) def serialize: Value = Value.Bool(b)
  def deserialize(value: Value): Try[Boolean] = value.tryAsBool

given [T](using s: Serializable[T]): Serializable[Option[T]] with
  extension (option: Option[T])
    def serialize: Value = option match
      case Some(value) => value.serialize
      case None        => Value.Null
  def deserialize(value: Value): Try[Option[T]] = value match
    case Value.Null => Success(None)
    case _          => Serializable.deserialize[T](value).map(Some(_))

given [T](using s: Serializable[T]): Serializable[List[T]] with
  extension (list: List[T])
    def serialize: Value = Value.List(list.map(_.serialize))
  def deserialize(value: Value): Try[List[T]] =
    value.tryAsList.flatMap { elements =>
      elements.foldRight(Try(List.empty[T])) { (elem, acc) =>
        for
          head <- s.deserialize(elem)
          tail <- acc
        yield head :: tail
      }
    }

given [T](using s: Serializable[T]): Serializable[Map[String, T]] with
  extension (obj: Map[String, T])
    def serialize: Value = Value.Obj(obj.mapValues(_.serialize).toMap)
  def deserialize(value: Value): Try[Map[String, T]] =
    value.tryAsObj.flatMap { obj =>
      obj.foldLeft(Try(Map.empty[String, T])) { case (acc, (key, value)) =>
        for
          deserializedValue <- s.deserialize(value)
          mapSoFar <- acc
        yield mapSoFar + (key -> deserializedValue)
      }
    }
