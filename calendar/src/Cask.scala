import cereal.*, cereal.given, backend.UJsonBackend
import cereal.Serializable.serializeWith
import scala.util.{Try, Success, Failure}
import java.time.LocalDateTime
import java.util.UUID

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

  private def html(content: String, status: Int = 200) =
    cask.Response(
      content,
      statusCode = status,
      headers = Seq("Content-Type" -> "text/html")
    )

  // #region HTML Routes

  @cask.get("/")
  def index() = html(Html.allCalendars(repo.calendars))

  @cask.get("/calendar/:uid")
  def calendarOverview(uid: String) =
    repo.calendar(uid) match
      case Some(c) => html(Html.calendarOverview(c))
      case None    => html(Html.notFound("Calendar not found"), status = 404)

  @cask.get("/calendars/add")
  def addCalendarForm() = html(Html.addCalendarForm())

  @cask.get("/calendars/import")
  def importCalendarForm() = html(Html.importCalendarForm())

  @cask.get("/calendar/:uid/event/:eventUid")
  def calendarEventOverview(uid: String, eventUid: String) =
    repo.event(uid, eventUid) match
      case Some(ev) => html(Html.calendarEventOverview(uid, ev))
      case None    => html(Html.notFound("Event not found"), status = 404)

  @cask.get("/calendar/:uid/events/add")
  def addCalendarEventForm(uid: String) = html(Html.addCalendarEventForm(uid))

  @cask.postForm("/calendar")
  def postCalendarForm(uid: String) =
    val calendar = Calendar(Some(uid), List())
    Try(repo.addCalendar(calendar))
    cask.Redirect(s"/calendar/$uid")

  @cask.postForm("/calendar/import")
  def postImportCalendarForm(name: String, file: cask.FormFile) =
    val content = os.read(os.Path(file.filePath.get))
    val icsFile = Serializable.deserializeWith[IcsFile](content, IcsBackend).get

    for c <- icsFile.calendars do
      val uid = s"$name-${UUID.randomUUID().toString()}"
      Try(repo.addCalendar(c.copy(uid = Some(uid))))

    cask.Redirect("/")

  @cask.postForm("/calendar/:calendarUid/event")
  def postCalendarEventForm(
      calendarUid: String,
      startDate: String,
      endDate: String,
      summary: String,
      description: Option[String] = None,
      location: Option[String] = None,
      file: cask.FormFile
  ) =
    val imageFile = os.Path(file.filePath.get)
    val image: Array[Byte] = os.read.bytes(imageFile)
    val imageBase64 = if image.nonEmpty then Some(Image.pngToDataUri(image)) else None

    val event = CalendarEvent(
      UUID.randomUUID().toString,
      LocalDateTime.parse(startDate),
      LocalDateTime.parse(endDate),
      summary,
      description,
      location,
      imageBase64
    )
    Try(repo.addEvent(calendarUid, event))
    cask.Redirect(s"/calendar/$calendarUid/event/${event.uid}")

  // #endregion

  // #region Api Routes

  @cask.get("/api/icals")
  def icals() =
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

  @cask.get("/api/ical/:uid")
  def ical(uid: String) =
    Try(repo.calendar(uid)) match
      case Success(cal) => cal match
        case Some(cal) => cask.Response(
            IcsFile(List(cal)).serializeWith(IcsBackend).get,
            headers = Seq("Content-Type" -> "text/calendar")
          )
        case None => cask.Response(
          "Calendar not found",
          statusCode = 404
        )
      case Failure(ex) =>
        json(
          Map(
            "error" -> "Failed to load calendars",
            "details" -> ex.toString()
          ),
          status = 500
        )

  @cask.get("/api/calendars")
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

  @cask.get("/api/calendar/:uid")
  def calendar(uid: String) =
    Try(repo.calendar(uid)) match
      case Success(cal) => optJson(cal)
      case Failure(ex)  =>
        json(
          Map("error" -> "Failed to load calendar", "details" -> ex.toString()),
          status = 500
        )

  @cask.post("/api/calendar")
  def addCalendar(uid: String) =
    val calendar = Calendar(Some(uid), List())
    Try(repo.addCalendar(calendar)) match
      case Success(_)  => json(calendar)
      case Failure(ex) =>
        json(
          Map("error" -> "Failed to add calendar", "details" -> ex.toString()),
          status = 500
        )

  @cask.get("/api/calendar/:calendarUid/event/:eventUid")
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

  @cask.post("/api/calendar/:calendarUid/event")
  def addCalendarEvent(
      calendarUid: String,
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
      UUID.randomUUID().toString,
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

  // #endregion

  initialize()
