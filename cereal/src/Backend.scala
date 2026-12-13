package cereal

import scala.util.{Try, Success, Failure}

/** A generic serialization backend used to turn a `Value` into a string, and a
  * string back into a `Value`
  */
trait SerializationBackend:
  def deserialize(input: String): Try[Value]
  def serialize(input: Value): Try[String]

/** Helper trait for list based backends (such as CSV)
  */
trait ListSerializationBackend extends SerializationBackend:
  def deserializeList(input: String): Try[ValueList]
  def serializeList(input: ValueList): Try[String]

  override def deserialize(input: String): Try[Value] =
    deserializeList(input).map(Value.List(_))

  override def serialize(input: Value): Try[String] =
    input.tryAsList.flatMap(serializeList)

/** Helper trait for object based backends (such as YAML or JSON)
  */
trait ObjectSerializationBackend extends SerializationBackend:
  def deserializeObject(input: String): Try[ValueObject]
  def serializeObject(input: ValueObject): Try[String]

  override def deserialize(input: String): Try[Value] =
    deserializeObject(input).map(Value.Obj(_))

  override def serialize(input: Value): Try[String] =
    input.tryAsObj.flatMap(serializeObject)
