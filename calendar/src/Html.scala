import java.time.format.DateTimeFormatter
import java.time.LocalDateTime
import java.time.LocalDate
object Html {
  private val dateFormatter = DateTimeFormatter.ofPattern("dd.MM.yyyy 'at' HH:mm")

  private def formatDateRange(startDate: LocalDateTime, endDate: LocalDateTime): String =
    if startDate.toLocalDate() == endDate.toLocalDate() then
      s"${startDate.format(dateFormatter)} - ${endDate.format(DateTimeFormatter.ofPattern("HH:mm"))}"
    else
      s"${startDate.format(dateFormatter)} - ${endDate.format(dateFormatter)}"

  private def escapeHtml(text: String): String =
    text
      .replace("&", "&amp;")
      .replace("<", "&lt;")
      .replace(">", "&gt;")
      .replace("\"", "&quot;")
      .replace("'", "&#39;")

  def page(title: String, body: String): String =
    s"""
       |<!DOCTYPE html>
       |<html lang="en">
       |<head>
       |  <meta charset="UTF-8">
       |  <meta name="viewport" content="width=device-width, initial-scale=1.0">
       |  <title>Calendar - $title</title>
       |</head>
       |<body>
       |  <header>
       |    <h1>$title</h1>
       |    <nav><a href="/">All calendars</a> | <a href="/calendars/add">Add Calendar</a> | <a href="/calendars/import">Import Calendar</a> | <a href="/about">About</a></nav>
       |  </header>
       |  <hr />
       |  <main>
       |    $body
       |  </main>
       |</body>
       |</html>
       |""".stripMargin

  def notFound(message: String): String =
    page("404 Not Found", s"<p>$message</p>")

  def allCalendars(calendars: List[Calendar]): String =
    page(
      "All Calendars",
      s"""
          |<ul>
          |${calendars.map(c => s"""<li><a href="/calendar/${c.uid.getOrElse("")}">${c.uid.getOrElse("Unnamed Calendar")}</a></li>""").mkString("\n")}
          |</ul>
          |""".stripMargin
    )

  def calendarOverview(calendar: Calendar): String =
    page(
      s"Calendar ${calendar.uid.getOrElse("")}",
      s"""
          |<h2>Events</h2>
          |<ul>
          |${calendar.events.sortBy(_.startDate).map(e => s"""<li><a href="/calendar/${calendar.uid.getOrElse("")}/event/${e.uid}">${escapeHtml(e.summary)} (${{formatDateRange(e.startDate, e.endDate)}})</a></li>""").mkString("\n")}
          |</ul>
          |<a href="/calendar/${calendar.uid.getOrElse("")}/events/add">Create Event</a> | <a href="/api/ical/${calendar.uid.getOrElse("")}">Download .ics File</a>
          |""".stripMargin
    )

  def calendarEventOverview(calendarUid: String, event: CalendarEvent): String =
    page(
      s"Event ${event.summary}",
      s"""
          |<a href="/calendar/${calendarUid}">< Back<a/>
          |<p><strong>UID:</strong> ${event.uid}</p>
          |<p><strong>Start:</strong> ${event.startDate.format(dateFormatter)}</p>
          |<p><strong>End:</strong> ${event.endDate.format(dateFormatter)}</p>
          |${event.description.map(d => s"<p><strong>Description:</strong> ${escapeHtml(d)}</p>").getOrElse("")}
          |${event.location.map(l => s"<p><strong>Location:</strong> ${escapeHtml(l)}</p>").getOrElse("")}
          |${event.base64Image.map(img => s"""<strong>Image</strong><br /><img src="$img" alt="Event Image"/>""").getOrElse("")}
          |""".stripMargin
    )

  def addCalendarForm(): String =
    page(
      "Add Calendar",
      s"""
          |<form action="/calendar" method="post">
          |  <label for="uid">UID:</label>
          |  <input type="text" id="uid" name="uid" required>
          |  <button type="submit">Add Calendar</button>
          |</form>
          |""".stripMargin
    )

  def importCalendarForm(): String =
    page(
      "Import Calendar",
      s"""
          |<form action="/calendar/import" method="post" enctype="multipart/form-data">
          |  <label for="name">Name:</label>
          |  <input type="text" id="name" name="name" required><br>
          |  <label for="file">ICS File:</label>
          |  <input type="file" id="file" name="file" accept=".ics" required><br>
          |  <button type="submit">Import Calendar</button>
          |</form>
          |""".stripMargin
    )

  def addCalendarEventForm(calendarUid: String): String =
    page(
      s"Add Event to Calendar $calendarUid",
      s"""
          |<form action="/calendar/$calendarUid/event" method="post" enctype="multipart/form-data">
          |  <label for="startDate">Start Date :</label>
          |  <input type="datetime-local" id="startDate" name="startDate" required><br>
          |
          |  <label for="endDate">End Date:</label>
          |  <input type="datetime-local" id="endDate" name="endDate" required><br>
          |
          |  <label for="summary">Summary:</label>
          |  <input type="text" id="summary" name="summary" required><br>
          |
          |  <label for="description">Description:</label>
          |  <textarea id="description" name="description"></textarea><br>
          |
          |  <label for="location">Location:</label>
          |  <input type="text" id="location" name="location"><br>
          |
          |  <label for="file">Image (PNG):</label>
          |  <input type="file" id="file" name="file"><br>
          |
          |  <button type="submit">Add Event</button>
          |</form>
          |""".stripMargin
    )
}
