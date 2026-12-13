val icalFile = """BEGIN:VCALENDAR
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

import cereal.Serializable.serializeWith

@main
def main(): Unit =
  val file =
    cereal.Serializable.deserializeWith[IcsFile](icalFile, IcsBackend).get
  println(file)

  val serializedFile = file.serializeWith(IcsBackend).get
  println(serializedFile)
