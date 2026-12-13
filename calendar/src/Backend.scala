import scala.util.Try
import cereal.Value
import cereal.ValueObject
import java.io.Reader
import scala.collection.mutable
import scala.util.Success
import scala.util.boundary
import scala.util.Failure
import scala.compiletime.ops.double

object IcsBackend extends cereal.ObjectSerializationBackend:
  override def deserializeObject(input: String): Try[Map[String, Value]] =
    deserializeObjectInner(
      input.linesIterator
        .map(_.split(":", 2))
        .filter(_.length == 2)
        .map(parts => (parts(0), parts(1)))
    )

  private def deserializeObjectInner(
      input: Iterator[(String, String)]
  ): Try[Map[String, Value]] =
    val map: mutable.Map[String, Value] = mutable.Map()
    val childObjects: mutable.Map[String, mutable.ArrayBuffer[Value]] =
      mutable.Map()

    boundary:
      while input.hasNext do
        val (key, value) = input.next()

        key match
          case "BEGIN" => {
            val child = deserializeObjectInner(input)
            child match
              case Success(child) => {
                val buffer =
                  childObjects.getOrElseUpdate(value, mutable.ArrayBuffer())
                buffer += Value.Obj(child)
              }
              case Failure(err) => boundary.break(Failure(err))
          }
          case "END" => {
            for (key, objs) <- childObjects do
              map(key) = Value.List(objs.toList)
            // exit early
            boundary.break(Success(map.toMap))
          }
          case _ => map(key) = Value.fromString(value)

      for (key, objs) <- childObjects do map(key) = Value.List(objs.toList)
      Success(map.toMap)

  override def serializeObject(input: ValueObject): Try[String] =
    val sb = StringBuilder()
    serializeObjectInner(input, sb).map(_ => sb.toString())

  private def serializeObjectInner(
      input: ValueObject,
      sb: StringBuilder
  ): Try[Unit] =
    boundary:
      for ((key, value), idx) <- input.zipWithIndex do
        value match
          case Value.List(values) => {
            for value <- values do
              val obj = value match
                case Value.Obj(obj) => obj
                case _              =>
                  boundary.break(
                    Failure(
                      RuntimeException(
                        "Only values of type .Obj are allowed in a List"
                      )
                    )
                  )

              sb.append("BEGIN:")
              sb.append(key)
              sb.append("\n")
              serializeObjectInner(obj, sb)
              sb.append("\nEND:")
              sb.append(key)

              if idx < input.size - 1 then sb.append("\n")
          }
          case Value.Obj(_) =>
            boundary.break(
              Failure(
                RuntimeException(
                  "Values of type .Obj are not allowed in an .ics file"
                )
              )
            )
          case _ => {
            sb.append(key)
            sb.append(":")
            // it is safe to .get here, because only
            // Value.List and Value.Obj would throw
            sb.append(value.asPrimitiveString.get)
            if idx < input.size - 1 then sb.append("\n")
          }

      Success(())
