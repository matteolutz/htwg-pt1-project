import cereal.*, cereal.given, backend.UJsonBackend
import cereal.Serializable.serializeWith
import scala.util.{Try, Success, Failure}
import java.time.LocalDateTime

val icalFile = """BEGIN:VCALENDAR
UID:TEST-CALENDAR-UID
VERSION:2.0
PRODID:-//Beispiel Firma//Kalender App//DE
BEGIN:VEVENT
UID:20261209T080000Z-123456@beispiel.de
DTSTAMP:20261209T080000Z
DTSTART:20261215T140000Z
DTEND:20261215T153000Z
SUMMARY:Projektbesprechung
DESCRIPTION:Abstimmung der nächsten Meilensteine.
LOCATION:Konferenzraum A / Online
END:VEVENT
END:VCALENDAR
"""

object Server extends cask.MainRoutes:
  override def host = "0.0.0.0"
  override def port = 8080

  private val file =
    cereal.Serializable.deserializeWith[IcsFile](icalFile, IcsBackend).get

  private val repo = SqlCalendarRepository("jdbc:sqlite:calendar.db")
  if repo.calendars.isEmpty then
    println("Filling database with initial data from icalFile...")
    for c <- file.calendars do Try(repo.addCalendar(c))

  private def json[S: cereal.Serializable](value: S, status: Int = 200) =
    cask.Response(
      value.serializeWith(UJsonBackend).get,
      statusCode = status,
      headers = Seq("Content-Type" -> "application/json")
    )

  private def optJson[S: cereal.Serializable](
      value: Option[S],
      status: Int = 200
  ) = value match
    case Some(v) => json(v, status)
    case None    => json(Map("error" -> "Not found"), status = 404)

  @cask.get("/")
  def index() = "Hello, World!"

  @cask.get("/ical")
  def ical() =
    Try(repo.calendars).map(IcsFile(_)) match
      case Success(file) =>
        cask.Response(
          file.serializeWith(IcsBackend).get,
          headers = Seq("Content-Type" -> "text/calendar")
        )
      case Failure(ex) =>
        json(
          Map(
            "error" -> "Failed to load calendars",
            "details" -> ex.toString()
          ),
          status = 500
        )

  @cask.get("/calendars")
  def calendar() =
    Try(repo.calendars).map(IcsFile(_)) match
      case Success(file) => json(file)
      case Failure(ex)   =>
        json(
          Map(
            "error" -> "Failed to load calendars",
            "details" -> ex.toString()
          ),
          status = 500
        )

  @cask.get("/calendar/:uid")
  def calendar(uid: String) =
    Try(repo.calendar(uid)) match
      case Success(cal) => optJson(cal)
      case Failure(ex)  =>
        json(
          Map("error" -> "Failed to load calendar", "details" -> ex.toString()),
          status = 500
        )

  @cask.post("/calendar")
  def addCalendar(uid: String) =
    val calendar = Calendar(Some(uid), List())
    Try(repo.addCalendar(calendar)) match
      case Success(_)  => json(calendar)
      case Failure(ex) =>
        json(
          Map("error" -> "Failed to add calendar", "details" -> ex.toString()),
          status = 500
        )

  @cask.get("/calendar/:calendarUid/event/:eventUid")
  def calendarEvent(calendarUid: String, eventUid: String) =
    Try(repo.event(calendarUid, eventUid)) match
      case Success(ev) => optJson(ev)
      case Failure(ex) =>
        json(
          Map(
            "error" -> "Failed to load calendar event",
            "details" -> ex.toString()
          ),
          status = 500
        )

  @cask.post("/calendar/:calendarUid/event")
  def addCalendarEvent(
      calendarUid: String,
      uid: String,
      startDate: String,
      endDate: String,
      summary: String,
      description: Option[String] = None,
      location: Option[String] = None,
      request: cask.Request
  ) =
    val image = request.bytes
    val imageBase64 = if image.nonEmpty then Some(Image.pngToDataUri(image)) else None

    val event = CalendarEvent(
      uid,
      LocalDateTime.parse(startDate),
      LocalDateTime.parse(endDate),
      summary,
      description,
      location,
      imageBase64
    )
    Try(repo.addEvent(calendarUid, event)) match
      case Success(_)  => json(event)
      case Failure(ex) =>
        json(
          Map(
            "error" -> "Failed to add calendar event",
            "details" -> ex.toString()
          ),
          status = 500
        )

  initialize()
