package cereal.backend

import scala.util.{Try, Success, Failure}
import scala.collection.mutable

import cereal.{ListSerializationBackend, Value}

case class CsvSerializationError(val message: String)
    extends RuntimeException(message)

class CsvBackend(val separator: String = ",") extends ListSerializationBackend {
  override def deserializeList(input: String): Try[List[Value]] =
    val lines = input.linesIterator.toList
    if lines.isEmpty then
      return Failure(CsvSerializationError("Cannot deserialize empty input"))

    val keys = lines(0).split(separator)

    val objs = lines
      .drop(1)
      .map(l => {
        val values = l.split(separator).map(Value.fromString(_))
        if values.length != keys.length then Map[String, Value]()
        else keys.zip(values).toMap
      })
      .filterNot(_.isEmpty)
      .map(Value.Obj(_))
      .toList

    Success(objs)

  override def serializeList(input: List[Value]): Try[String] =
    if input.isEmpty then
      return Failure(CsvSerializationError("Cannot serialize empty input list"))

    val keys = (input(0).keys match
      case Success(keys)      => keys
      case Failure(exception) => return Failure(exception)
    ).toList

    // write the header
    val sb = StringBuilder()
    for (key, idx) <- keys.zipWithIndex do
      sb.append(key)
      if idx < keys.size - 1 then sb.append(separator)
    sb.append("\n")

    // write the data
    for row <- input do
      for (key, idx) <- keys.zipWithIndex do
        val value = row.getKey(key).flatMap(_.asPrimitiveString).getOrElse("")
        sb.append(value)

        if idx < keys.size - 1 then sb.append(separator)
      sb.append("\n")

    Success(sb.toString)
}
