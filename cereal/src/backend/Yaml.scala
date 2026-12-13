package cereal.backend

import scala.util.{Try, Success}

import cereal.{Value, ValueObject}
import cereal.ObjectSerializationBackend

import scala.util.boundary
import javax.security.auth.login.FailedLoginException
import scala.util.Failure
import scala.compiletime.ops.double

object YamlBackend extends ObjectSerializationBackend:
  override def deserializeObject(input: String): Try[ValueObject] = ???

  override def serializeObject(input: ValueObject): Try[String] =
    val sb = StringBuilder()
    serializeObjectInner(input, sb).map(_ => sb.toString())

  private def serializeValue(
      value: Value,
      sb: StringBuilder,
      level: Int,
      isInList: Boolean
  ): Try[Unit] =
    value match
      case Value.Str(str) => {
        if !isInList then sb.append(" ")
        sb.append(s"\"$str\"")
        Success(())
      }
      case Value.Num(num) => {
        if !isInList then sb.append(" ")
        sb.append(num)
        Success(())
      }
      case Value.Bool(bool) => {
        if !isInList then sb.append(" ")
        sb.append(if bool then "true" else "false")
        Success(())
      }
      case Value.Null => {
        if !isInList then sb.append(" ")
        sb.append("null")
        Success(())
      }
      case Value.Obj(obj) => {
        sb.append("\n")
        serializeObjectInner(obj, sb, level + 1)
      }
      case Value.List(list) => {
        sb.append("\n")
        boundary:
          for elem <- list do
            sb.append("  " * (level + 1));
            sb.append("- ");

            val result = elem match {
              case Value.Obj(obj) =>
                serializeObjectInner(obj, sb, level + 2, true)
              case _ => serializeValue(elem, sb, level + 2, true)
            }

            if result.isFailure then
              boundary.break(Failure(result.toEither.left.get))

            sb.append("\n")

          Success(())
      }

  private def serializeObjectInner(
      input: ValueObject,
      sb: StringBuilder,
      level: Int = 0,
      isInList: Boolean = false
  ): Try[Unit] =
    boundary:
      for ((key, value), idx) <- input.zipWithIndex do
        if idx > 0 || !isInList then sb.append("  " * level) // indentation

        sb.append(s"$key:")

        serializeValue(value, sb, level, false) match
          case Failure(exc) => boundary.break(Failure(exc))
          case Success(_)   => {}

        if idx < input.size - 1 then sb.append("\n")

      Success(())
