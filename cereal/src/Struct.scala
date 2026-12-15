package cereal

import scala.collection.mutable
import scala.util.{Failure, Try}
import scala.util.Success

class StructSerializer:
  private val map: mutable.Map[String, Value] = mutable.Map()

  def field[V: Serializable](name: String, value: V) =
    map(name) = value.serialize

  def toValue: Value = Value.Obj(map.toMap)

class StructDeserializer(obj: ValueObject):
  def field[V: Serializable](name: String): Try[V] =
    obj.get(name) match
      case Some(v) => Serializable.deserialize[V](v)
      case None    => Failure(RuntimeException(s"Field \"$name\" not found"))

  def optionalField[V: Serializable](name: String): Try[Option[V]] =
    obj.get(name) match
      case Some(v) => Serializable.deserialize[V](v).map(Some(_))
      case None    => Success(None)

/**
* Serializes a struct into a Value object using the provided init function.
*/
def struct(init: StructSerializer ?=> Unit): Value =
  given ser: StructSerializer = StructSerializer()
  init
  ser.toValue

/**
* Should be called within a struct init function to serialize a field into the struct.
*
* Example usage:
* {{{
* struct {
*  field("name", "John Doe")
*  field("age", 30)
* }
* }}}
*/
def field[V: Serializable](name: String, value: V)(using
    ser: StructSerializer
) =
  ser.field(name, value)

/**
* Should be called within a struct init function to serialize an optional field into the struct.
* If the value is None, the field will not be included in the serialized struct.
*
* The usage is similar to the `field` function, but it takes an `Option[V]` instead of a `V`.
*/
def optField[V: Serializable](name: String, value: Option[V])(using
    ser: StructSerializer
) =
  value match
    case Some(value) => ser.field(name, value)
    case None        => {}

/**
* Deserializes a struct from a Value object using the provided init function.
*/
def deStruct[A](value: Value)(init: StructDeserializer ?=> Try[A]): Try[A] =
  value.tryAsObj.flatMap { obj =>
    given StructDeserializer = StructDeserializer(obj)
    init
  }

/**
* Should be called within a struct deserialization function to deserialize a field from the struct.
*
* Example usage:
* {{{
* deStruct(value) {
*  for
*    name <- deField[String]("name")
*    age <- deField[Int]("age")
*  yield Person(name, age)
* }
* }}}
*/
def deField[V: Serializable](name: String)(using
    de: StructDeserializer
): Try[V] =
  de.field[V](name)

/**
* Should be called within a struct deserialization function to deserialize an optional field from the struct.
* If the field is not present, it will return None.
*
* The usage is similar to the `deField` function, but it returns an `Option[V]` instead of a `V`.
*/
def deOptField[V: Serializable](name: String)(using
    de: StructDeserializer
): Try[Option[V]] =
  de.optionalField[V](name)
