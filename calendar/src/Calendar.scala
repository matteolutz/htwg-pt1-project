import cereal.Value
import scala.util.Try
import cereal.struct
import cereal.field
import cereal.given
import java.time.format.DateTimeFormatter
import java.time.ZoneOffset
import java.time.LocalDateTime
import cereal.deStruct
import cereal.deField
import cereal.deOptField
import cereal.optField
import cereal.Stringable

case class CalendarEvent(
    val uid: String,
    val startDate: LocalDateTime,
    val endDate: LocalDateTime,
    val summary: String,
    val description: Option[String],
    val location: Option[String],
    val base64Image: Option[String]
)
object CalendarEvent {
  private val formatter =
    DateTimeFormatter.ofPattern("yyyyMMdd'T'HHmmss'Z'").withZone(ZoneOffset.UTC)

  given cereal.Serializable[CalendarEvent] with
    extension (s: CalendarEvent)
      def serialize: Value =
        struct {
          field("UID", s.uid)
          field("DTSTART", formatter.format(s.startDate))
          field("DTEND", formatter.format(s.endDate))
          field("SUMMARY", s.summary)
          optField("DESCRIPTION", s.description)
          optField("LOCATION", s.location)
          optField("BASE64IMAGE", s.base64Image)
        }

    def deserialize(value: Value): Try[CalendarEvent] =
      deStruct(value) {
        for
          uid <- deField[Stringable]("UID")
          dtStart <- deField[String]("DTSTART").flatMap(s =>
            Try(LocalDateTime.parse(s, formatter))
          )
          dtEnd <- deField[String]("DTEND").flatMap(s =>
            Try(LocalDateTime.parse(s, formatter))
          )
          summary <- deField[String]("SUMMARY")
          description <- deOptField[String]("DESCRIPTION")
          location <- deOptField[String]("LOCATION")
          base64Image <- deOptField[String]("BASE64IMAGE")
        yield CalendarEvent(uid.value, dtStart, dtEnd, summary, description, location, base64Image)
      }
}

case class Calendar(val uid: Option[String], val events: List[CalendarEvent])
object Calendar {
  given cereal.Serializable[Calendar] with
    extension (s: Calendar)
      def serialize: Value =
        struct {
          optField("UID", s.uid)
          field("VEVENT", s.events)
        }

    def deserialize(value: Value): Try[Calendar] =
      deStruct(value) {
        for
          uid <- deOptField[Stringable]("UID")
          events <- deField[List[CalendarEvent]]("VEVENT")
        yield Calendar(uid.map(_.value), events)
      }
}

case class IcsFile(val calendars: List[Calendar])
object IcsFile {
  given cereal.Serializable[IcsFile] with
    extension (s: IcsFile)
      def serialize: Value =
        struct {
          field("VCALENDAR", s.calendars)
        }

    def deserialize(value: Value): Try[IcsFile] =
      deStruct(value) {
        for calendars <- deField[List[Calendar]]("VCALENDAR")
        yield IcsFile(calendars)
      }
}
