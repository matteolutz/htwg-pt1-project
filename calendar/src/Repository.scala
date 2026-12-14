import cereal.Serializable.serializeWith
import java.time.LocalDateTime

import scalasql.SqliteDialect.given

trait CalendarRepository:
  def calendars: List[Calendar]
  def addCalendar(c: Calendar): Unit
  def calendar(uid: String): Option[Calendar] =
    calendars.find(_.uid.contains(uid))

  def event(calendarUid: String, eventUid: String): Option[CalendarEvent] =
    calendar(calendarUid).flatMap(_.events.find(_.uid == eventUid))
  def addEvent(calendarUid: String, event: CalendarEvent): Unit

/** JSON Repository
  */

class JsonCalendarRepository(file: os.Path) extends CalendarRepository:
  private def load: IcsFile =
    if os.exists(file) then
      cereal.Serializable.deserializeWith(os.read(file), IcsBackend).get
    else IcsFile(List())
  private def save(icsFile: IcsFile): Unit =
    os.write.over(file, icsFile.serializeWith(IcsBackend).get)

  override def calendars: List[Calendar] = load.calendars
  override def addCalendar(c: Calendar): Unit = save(
    load.copy(calendars = load.calendars :+ c)
  )

  override def addEvent(calendarUid: String, event: CalendarEvent): Unit =
    val icsFile = load
    val updatedCalendars = icsFile.calendars.map { calendar =>
      if calendar.uid.contains(calendarUid) then
        calendar.copy(events = calendar.events :+ event)
      else calendar
    }
    save(icsFile.copy(calendars = updatedCalendars))

/** SQL Repository
  */

case class CalendarRow[T[_]](uid: T[String])
object CalendarRow extends scalasql.Table[CalendarRow]

case class CalendarEventRow[T[_]](
    uid: T[String],
    calendarUid: T[String],
    startDate: T[LocalDateTime],
    endDate: T[LocalDateTime],
    summary: T[String],
    description: T[Option[String]],
    location: T[Option[String]],
    base64Image: T[Option[String]]
)
object CalendarEventRow extends scalasql.Table[CalendarEventRow]

object Schema:
  val ddl = List(
    "CREATE TABLE IF NOT EXISTS calendar_row (uid TEXT PRIMARY KEY)",
    "CREATE TABLE IF NOT EXISTS calendar_event_row (uid TEXT PRIMARY KEY, calendar_uid TEXT, start_date TEXT, end_date TEXT, summary TEXT, description TEXT, location TEXT, base64_image TEXT, FOREIGN KEY(calendar_uid) REFERENCES Calendar(uid))"
  )

class SqlCalendarRepository(url: String) extends CalendarRepository:
  private val db = org.sqlite.SQLiteDataSource()
  db.setUrl(url)

  private val client =
    scalasql.DbClient.DataSource(db, config = new scalasql.Config {})
  client.transaction(db =>
    Schema.ddl.foreach(db.updateRaw(_))
  ) // creates the tables

  override def calendars: List[Calendar] = client.transaction { db =>
    db.run(CalendarRow.select)
      .map { row =>
        val events = db
          .run(CalendarEventRow.select.filter(_.calendarUid === row.uid))
          .map { eventRow =>
            CalendarEvent(
              eventRow.uid,
              eventRow.startDate,
              eventRow.endDate,
              eventRow.summary,
              eventRow.description,
              eventRow.location,
              eventRow.base64Image
            )
          }

        Calendar(Some(row.uid), events.toList)
      }
      .toList
  }

  override def calendar(uid: String): Option[Calendar] = client.transaction {
    db =>
      db.run(CalendarRow.select.filter(_.uid === uid)).headOption.map { row =>
        val events = db
          .run(CalendarEventRow.select.filter(_.calendarUid === row.uid))
          .map { eventRow =>
            CalendarEvent(
              eventRow.uid,
              eventRow.startDate,
              eventRow.endDate,
              eventRow.summary,
              eventRow.description,
              eventRow.location,
              eventRow.base64Image
            )
          }

        Calendar(Some(row.uid), events.toList)
      }
  }

  override def addCalendar(c: Calendar): Unit = client.transaction { db =>
    c.uid match
      case Some(uid) =>
        db.run(CalendarRow.insert.columns(_.uid := uid))
        for event <- c.events do
          db.run(
            CalendarEventRow.insert.columns(
              _.uid := event.uid,
              _.calendarUid := uid,
              _.startDate := event.startDate,
              _.endDate := event.endDate,
              _.summary := event.summary,
              _.description := event.description,
              _.location := event.location,
              _.base64Image := event.base64Image
            )
          )
      case None =>
        throw IllegalArgumentException("Calendar must have a UID")
  }

  override def event(
      calendarUid: String,
      eventUid: String
  ): Option[CalendarEvent] = client.transaction { db =>
    db.run(
      CalendarEventRow.select
        .filter((r) => r.uid === eventUid && r.calendarUid === calendarUid)
    ).headOption
      .map { row =>
        CalendarEvent(
          row.uid,
          row.startDate,
          row.endDate,
          row.summary,
          row.description,
          row.location,
          row.base64Image
        )
      }
  }

  override def addEvent(calendarUid: String, event: CalendarEvent): Unit =
    client.transaction { db =>
      db.run(
        CalendarEventRow.insert.columns(
          _.uid := event.uid,
          _.calendarUid := calendarUid,
          _.startDate := event.startDate,
          _.endDate := event.endDate,
          _.summary := event.summary,
          _.description := event.description,
          _.location := event.location,
          _.base64Image := event.base64Image
        )
      )
    }
