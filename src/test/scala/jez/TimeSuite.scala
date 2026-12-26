package jez

import java.nio.file.Files
import java.time.format.DateTimeFormatter
import java.time.temporal.IsoFields
import java.time.{Duration as Exact, Instant, LocalDate, LocalDateTime, ZoneId}
import java.util.Locale

import scala.util.Random

import jez.lower.BuildMode

class TimeSuite extends ProgramChecks:

  private lazy val show =
    """fn show[T](result: Result[T, Error]): Unit = result match {
      |  case Ok(value) => print(value)
      |  case Err(e)    => print("Err: ${e.message}")
      |}""".stripMargin

  private def program(body: String): String = s"import jez.time.*\nfn main(): Unit = {\n$body\n}\n$show\n$numbers"

  private def testBody(name: String, body: String)(expected: String*)(using munit.Location): Unit =
    testProgram(name, program(body.stripMargin))(expected*)

  private def testAgainst(name: String, body: String)(expected: => Seq[String])(using munit.Location): Unit =
    test(name) {
      for mode <- BuildMode.values do
        val outcome = run(program(body.stripMargin), mode)
        assertEquals((outcome.status, outcome.errors), (0, ""))
        for (found, line) <- outcome.output.linesIterator.zipAll(expected.iterator, "nothing", "nothing") do assertEquals(found, line)
    }

  // Lengths

  testBody(
    "exact lengths",
    """print("${5.seconds} ${90.minutes} ${36.hours} ${1500.milliseconds} ${7.microseconds} ${3.nanoseconds} ${1.5.hours}")
      |print("${5.seconds - 90.seconds} ${-(1.nanoseconds)} ${-1500.milliseconds} ${Duration.zero} ${0.1.seconds + 0.2.seconds}")
      |print("${90.minutes * 3} ${10.seconds / 4} ${-(10.seconds) / 3} ${10.seconds / -3} ${3.hours.ratio(90.minutes)}")
      |print("${36.hours.toDays} ${36.hours.toHours} ${100.seconds.toMinutes} ${1500.milliseconds.toSeconds} ${-1500.milliseconds.toSeconds}")
      |print("${-1500.milliseconds.toMilliseconds} ${1.seconds.toMicroseconds} ${-1.nanoseconds.toNanoseconds} ${2.hours.toNanoseconds}")
      |print("${1.hours > 59.minutes} ${60.minutes == 1.hours} ${-1.nanoseconds < Duration.zero} ${(-5).seconds.abs} ${(-5).seconds.isNegative}")
      |print(Vector(3.seconds, 1.hours, 2.nanoseconds).sorted)
      |print(Map(60.seconds -> "a")[1.minutes])
      |vl text: String = 90.minutes.toString
      |print(text.size)"""
  )(
    "PT5S PT1H30M PT36H PT1.5S PT0.000007S PT0.000000003S PT1H30M",
    "-PT1M25S -PT0.000000001S -PT1.5S PT0S PT0.3S",
    "PT4H30M PT2.5S -PT3.333333333S -PT3.333333333S 2.0",
    "1 36 1 1 -1",
    "-1500 1000000 -1 7200000000000",
    "true true true PT5S true",
    "Vector(PT0.000000002S, PT3S, PT1H)", "a", "7"
  )

  testBody(
    "the longest lengths in small units",
    """vl longest = 9223372036L.seconds + 854775807.nanoseconds
      |vl least = -(longest + 1.nanoseconds)
      |print("${9223372036L.seconds.toNanoseconds} ${longest.toNanoseconds} ${least.toNanoseconds} ${(-longest).toNanoseconds}")
      |vl wide = 9223372036854L.seconds + 775807.microseconds
      |vl low = -(wide + 1.microseconds)
      |print("${wide.toMicroseconds} ${low.toMicroseconds} ${(low - 999.nanoseconds).toMicroseconds} ${(wide + 999.nanoseconds).toMicroseconds}")"""
  )(
    "9223372036000000000 9223372036854775807 -9223372036854775808 -9223372036854775807",
    "9223372036854775807 -9223372036854775808 -9223372036854775808 9223372036854775807"
  )

  test("lengths that don't fit in a Long") {
    for
      (text, unit) <- List(
        "(9223372036L.seconds + 854775808.nanoseconds).toNanoseconds" -> "nanoseconds", "(-(9223372036L.seconds) - 854775809.nanoseconds).toNanoseconds" -> "nanoseconds",
        "(9223372036854L.seconds + 775808.microseconds).toMicroseconds" -> "microseconds", "(-(9223372036854L.seconds) - 775809.microseconds).toMicroseconds" -> "microseconds"
      )
      mode <- BuildMode.values
    do
      val found = run(program(s"print($text)"), mode)
      assertEquals((found.status, found.output), (1, ""), text)
      assert(found.errors.contains(s"the $unit of this Duration don't fit in Long"), found.errors)
  }

  testBody(
    "periods",
    """vl p = 1.years + 2.months + 3.days
      |print("$p ${p.years} ${p.months} ${p.days} ${p.totalMonths} ${p * 2} ${-p} ${p - p} ${2.weeks} ${1.months - 1.days}")
      |print("${12.months == 1.years} ${Period.zero.isZero}")"""
  )("P1Y2M3D 1 2 3 14 P2Y4M6D -P1Y2M3D P0D P14D P1M-1D", "true true")

  testBody(
    "lengths as text",
    """for (text : Vector("PT1H30M", "-PT1.5S", "PT-0.5S", "P1DT2H", "PT0S", "+PT36H", "PT1M-30S")) show(Duration.parse(text))
      |for (text : Vector("", "P", "PT", "1H", "PT1", "PT1M1H", "PT1.5M", "P1M", "PT1S ", "PT.5S", "PT9999999999999H", "P1D2D")) show(Duration.parse(text))
      |for (text : Vector("P1Y2M3D", "-P1Y-2M", "P2W", "P0D", "P", "P1D1M", "P1DT1H", "P999999999Y")) show(Period.parse(text))"""
  )(
    (List("PT1H30M", "-PT1.5S", "-PT0.5S", "PT26H", "PT0S", "PT36H", "PT30S")
      ++ List("", "P", "PT", "1H", "PT1", "PT1M1H", "PT1.5M", "P1M", "PT1S ", "PT.5S").map(t => s"Err: '$t' is not a duration like PT1H30M")
      ++ List("Err: 'PT9999999999999H' is too long for a Duration", "Err: 'P1D2D' is not a duration like PT1H30M")
      ++ List("P1Y2M3D", "-P10M", "P14D", "P0D")
      ++ List("P", "P1D1M", "P1DT1H").map(t => s"Err: '$t' is not a period like P1Y2M3D")
      :+ "Err: 'P999999999Y' is too long for a Period")*
  )

  // These types put together texts while they are written into another one.
  testBody(
    "values as text",
    """vl at = DateTime(Date(2026, 12, 24), Time(18, 30, 5)).in(Zone("Europe/Warsaw"))
      |vl text = "a ${at.date} b ${at.time} c ${at.dateTime} d $at e ${at.instant} f ${at.offset} g ${1.months} h ${at.zone} i ${Vector(at.date, at.date)} j"
      |print("${text.size} $text ${"<$text>".size}")
      |print("${at.date.toString.size} ${at.toString} ${(at.date, "x${at.time}y").toString.reversed}")
      |print("-${at.format("yyyy '#' MMMM")}-${"[${at.date}]".toUpperCase}-")"""
  )(
    "175 a 2026-12-24 b 18:30:05 c 2026-12-24T18:30:05 d 2026-12-24T18:30:05+01:00[Europe/Warsaw] e 2026-12-24T17:30:05Z f PT1H g P1M h Europe/Warsaw i Vector(2026-12-24, 2026-12-24) j 177",
    "10 2026-12-24T18:30:05+01:00[Europe/Warsaw] " + "(2026-12-24, x18:30:05y)".reverse, "-2026 # December-[2026-12-24]-"
  )

  // Dates and times

  testBody(
    "dates and times",
    """vl day = Date(2026, 12, 24)
      |vl at = DateTime(day, Time(18, 30))
      |print("$day ${day.weekday} ${day.weekday.isWeekend} ${day.week} ${day.dayOfYear} ${day.isLeapYear} ${day.daysInMonth}")
      |print("${Date(2026, 1, 31) + 1.months} ${Date(2024, 1, 31) + 1.months} ${Date(2024, 2, 29) + 1.years} ${day - 24.days} ${day + (1.months - 1.weeks)}")
      |print("${day.until(Date(2028, 2, 29))} ${day.daysUntil(Date(2027, 1, 1))} ${Date(2026, 1, 31).until(Date(2026, 2, 28))}")
      |print("${day.next(Weekday.Thursday)} ${day.next(Weekday.Friday)} ${day.previous(Weekday.Thursday)} ${day.previous(Weekday.Monday)}")
      |print("${day.firstOfMonth} ${Date(2024, 2, 5).lastOfMonth} ${Date(2024, 2, 29).withYear(2025)} ${day.withMonth(2)} ${day.withDay(1)}")
      |print(Date(2026, 12, 30).datesUntil(Date(2027, 1, 2)))
      |print("$at ${at + 6.hours} ${at + 2.months} ${at - 18.hours - 31.minutes} ${at - DateTime(day, Time.noon)} ${at.hour} ${at.weekday}")
      |print("${Time(23, 0) + 2.hours} ${Time(1, 0) - 2.hours} ${Time(18, 30) - Time(12, 0)} ${Time(1, 2, 3, 4000)} ${Time.midnight - 1.nanoseconds} ${Time(18, 44).floor(15.minutes)}")
      |print("${Date(2020, 1, 1) < day} ${Vector(at + 1.days, at).sorted} ${Set(day, Date(2026, 12, 24)).size} ${Date(-44, 3, 15)}")
      |day match { case Date(year, month, 24) => print("$year-$month") case _ => print("no") }
      |vl kind = day.weekday match { case Weekday.Saturday => "free" case Weekday.Sunday => "free" case _ => "work" }
      |print(kind)"""
  )(
    "2026-12-24 Thursday false 52 358 false 31",
    "2026-02-28 2024-02-29 2025-02-28 2026-11-30 2027-01-17",
    "P1Y2M5D 8 P28D",
    "2026-12-31 2026-12-25 2026-12-17 2026-12-21",
    "2026-12-01 2024-02-29 2025-02-28 2026-02-24 2026-12-01",
    "Vector(2026-12-30, 2026-12-31, 2027-01-01)",
    "2026-12-24T18:30 2026-12-25T00:30 2027-02-24T18:30 2026-12-23T23:59 PT6H30M 18 Thursday",
    "01:00 23:00 PT6H30M 01:02:03.000004 23:59:59.999999999 18:30",
    "true Vector(2026-12-24T18:30, 2026-12-25T18:30) 1 -0044-03-15", "2026-12", "work"
  )

  private val random = Random(1)

  /** Numbers that look random. A program makes the same ones, because the compiler needs much stack for hundreds of written values. */
  private final class Numbers:
    private var state = 1L
    def next(from: Long, until: Long): Long =
      state = state * 48271 % 2147483647
      from + state * 1000003 % (until - from)

  private lazy val numbers =
    """class Numbers {
      |  private mt state = 1L
      |  fn next(from: Long, until: Long): Long = {
      |    state = state * 48271L % 2147483647L
      |    from + state * 1000003L % (until - from)
      |  }
      |}
      |""".stripMargin

  private val pairs =
    val random = Numbers()
    List.fill(2000)((LocalDate.of(1970, 1, 1).plusDays(random.next(-700000, 2900000)), random.next(-500, 500), random.next(-5000, 5000)))
  testAgainst(
    "dates are those of java.time",
    s"""vl random = Numbers()
       |for (i : 0 until 2000) {
       |  vl d = Date(1970, 1, 1) + random.next(-700000L, 2900000L).toInt.days
       |  vl months = random.next(-500L, 500L).toInt
       |  vl days = random.next(-5000L, 5000L).toInt
       |  vl end = d + (months.months + days.days)
       |  vl gap = d.until(end)
       |  print("$$d $$end $${d.weekday.number} $${d.week} $${d.weekYear} $${d.dayOfYear} $${d.daysUntil(end)} $${d + gap == end} $${if (end < d) "" else gap.totalMonths.toString + " " + gap.days.toString}")
       |}"""
  ) {
    pairs.map { (d, months, days) =>
      val end = d.plusMonths(months).plusDays(days)
      val gap = d.until(end)
      s"$d $end ${d.getDayOfWeek.getValue} ${d.get(IsoFields.WEEK_OF_WEEK_BASED_YEAR)} ${d.get(IsoFields.WEEK_BASED_YEAR)} ${d.getDayOfYear} ${end.toEpochDay - d.toEpochDay} true "
        + (if end.isBefore(d) then "" else s"${gap.toTotalMonths} ${gap.getDays}")
    }
  }

  testAgainst(
    "every day of many years",
    """mt day = Date(-9999, 1, 1)
      |mt sum = 0L
      |mt before = day - Period.zero
      |for (i : 1 to 7304483) {
      |  sum = sum * 31L % 1000000007L + (day.year * 400 + day.month * 32 + day.day + day.weekday.number).toLong
      |  before = day
      |  if (i < 7304483) day = day + 1.days
      |}
      |print("$day $sum")"""
  ) {
    var day = LocalDate.of(-9999, 1, 1)
    var sum = 0L
    for i <- 1 to 7304483 do
      sum = sum * 31 % 1000000007L + (day.getYear * 400 + day.getMonthValue * 32 + day.getDayOfMonth + day.getDayOfWeek.getValue)
      if i < 7304483 then day = day.plusDays(1)
    List(s"$day $sum")
  }

  private val moments =
    val random = Numbers()
    List.fill(2000)((random.next(-60000000000L, 250000000000L), random.next(0, 1000000000), random.next(-1000000000000000L, 1000000000000000L)))
  testAgainst(
    "instants and durations are those of java.time",
    s"""vl random = Numbers()
       |for (i : 0 until 2000) {
       |  vl s = random.next(-60000000000L, 250000000000L)
       |  vl n = random.next(0L, 1000000000L)
       |  vl d = random.next(-1000000000000000L, 1000000000000000L)
       |  vl at = Instant.ofSeconds(s) + n.nanoseconds
       |  vl length = d.nanoseconds
       |  vl end = at + length
       |  print("$$at $${end.utc} $${end - at == length} $${end - length == at} $${at.toMilliseconds} $${length.abs * 7} $${length.toMilliseconds} $${(length / 3).toNanoseconds}")
       |}"""
  ) {
    moments.map { (s, n, d) =>
      val at = Instant.ofEpochSecond(s, n)
      s"$at ${LocalDateTime.ofInstant(at.plusNanos(d), ZoneId.of("UTC"))} true true ${at.toEpochMilli} ${Exact.ofNanos(d.abs).multipliedBy(7)} ${d / 1000000} ${d / 3}"
    }
  }

  // Zones

  testBody(
    "clocks that change",
    """vl warsaw = Zone("Europe/Warsaw")
      |vl missing = DateTime(Date(2026, 3, 29), Time(2, 30))
      |vl double = DateTime(Date(2026, 10, 25), Time(2, 30))
      |print("${missing.in(warsaw)} ${double.in(warsaw)} ${double.in(warsaw, later = true)}")
      |show(missing.inExactly(warsaw))
      |show(double.inExactly(warsaw))
      |show(double.inExactly(Zone.utc))
      |vl before = DateTime(Date(2026, 3, 28), Time(12, 0)).in(warsaw)
      |print("${before + 1.days} ${before + 24.hours} ${before + 1.days - before}")
      |vl second = double.in(warsaw, later = true)
      |print("${second + 0.days} ${second + 1.days} ${second - 1.hours} ${second > double.in(warsaw)}")
      |print("${warsaw.isSummerTime(second.instant)} ${warsaw.offset(before.instant)} ${warsaw.nextChange(before.instant)} ${Zone.utc.nextChange(before.instant)}")
      |vl cairo = Zone("Africa/Cairo")
      |print("${Date(2010, 9, 10).startIn(cairo)} ${Date(1995, 4, 28).startIn(cairo)}")
      |print("${Date(2011, 12, 30).startIn(Zone("Pacific/Apia"))} ${before.startOfDay}")
      |vl fixed = Zone.ofOffset(-(210.minutes))
      |print("$fixed ${before.in(fixed)} ${Zone("+02:00")} ${Zone("Asia/Kathmandu").offset(before.instant)}")"""
  )(
    "2026-03-29T03:30+02:00[Europe/Warsaw] 2026-10-25T02:30+02:00[Europe/Warsaw] 2026-10-25T02:30+01:00[Europe/Warsaw]",
    "Err: 2026-03-29T02:30 doesn't exist in Europe/Warsaw", "Err: 2026-10-25T02:30 happens twice in Europe/Warsaw", "2026-10-25T02:30Z",
    "2026-03-29T12:00+02:00[Europe/Warsaw] 2026-03-29T13:00+02:00[Europe/Warsaw] PT23H",
    "2026-10-25T02:30+01:00[Europe/Warsaw] 2026-10-26T02:30+01:00[Europe/Warsaw] 2026-10-25T02:30+02:00[Europe/Warsaw] true",
    "false PT1H Some(2026-03-29T01:00:00Z) None",
    "2010-09-10T01:00+03:00[Africa/Cairo] 1995-04-28T01:00+03:00[Africa/Cairo]",
    "2011-12-31T00:00+14:00[Pacific/Apia] 2026-03-28T00:00+01:00[Europe/Warsaw]",
    "-03:30 2026-03-28T07:30-03:30 +02:00 PT5H45M"
  )

  /** Zones whose rules for these years don't change anymore, so that every version of the rules has the same. */
  private val zones = List(
    "Europe/Warsaw", "America/New_York", "Europe/Dublin", "Australia/Lord_Howe", "Pacific/Apia", "Asia/Kathmandu", "America/Sao_Paulo",
    "Africa/Casablanca", "Asia/Pyongyang", "America/St_Johns", "Europe/London", "Pacific/Chatham", "Asia/Tehran", "Etc/GMT+5"
  )
  test("zones are those of java.time, with the rules of the system and with the built-in ones") {
    val source = program(
      s"""for (name : Vector(${zones.map(z => s"\"$z\"").mkString(", ")})) {
         |  vl zone = Zone(name)
         |  mt s = -1000000000L
         |  while (s < 1735000000L) {
         |    vl at = Instant.ofSeconds(s).in(zone)
         |    vl local = at.dateTime
         |    print("$$at $${local.in(zone).instant} $${local.in(zone, later = true).instant} $${(at + 1.months).instant}")
         |    s += 1234567L
         |  }
         |}""".stripMargin
    )
    val expected =
      for
        name <- zones
        s <- -1000000000L until 1735000000L by 1234567L
      yield
        val zone = ZoneId.of(name)
        val at = Instant.ofEpochSecond(s).atZone(zone)
        val local = at.toLocalDateTime.atZone(zone)
        // RFC 9557 has the offset +00:00 here, as Z says nothing about the clocks of the zone.
        s"${at.toString.replace("Z[", "+00:00[")} ${local.toInstant} ${local.withLaterOffsetAtOverlap.toInstant} ${at.plusMonths(1).toInstant}"
    for environment <- List(Map.empty[String, String], Map("TZDIR" -> "/nowhere")) do
      val outcome = run(source, BuildMode.Development, environment = environment)
      assertEquals((outcome.status, outcome.errors), (0, ""))
      for (found, line) <- outcome.output.linesIterator.zipAll(expected.iterator, "nothing", "nothing") do assertEquals(found, line)
  }

  test("the zone of the system") {
    val source = program("print(\"${Zone.system} ${Zoned.now().zone == Zone.system} ${Date.today() == DateTime.now().date}\")")
    def systemIn(name: String) = run(source, BuildMode.Release, environment = Map("TZ" -> name)).output
    assertEquals(systemIn("Asia/Tokyo"), "Asia/Tokyo true true\n")
    assertEquals(systemIn(":America/Lima"), "America/Lima true true\n")
    assertEquals(systemIn("nonsense"), "UTC true true\n")
  }

  testBody(
    "names of zones",
    """for (name : Vector("Europe/Cracow", "europe/warsaw", "", "../../etc/passwd", "/etc/localtime", "Europe", "+25:00", "+2", "+02:60", "+18:01", "Z", "-00:00", "+1830", "-18:00")) show(Zone.of(name))"""
  )(
    "Err: there is no time zone 'Europe/Cracow'", "Err: there is no time zone 'europe/warsaw'", "Err: there is no time zone ''",
    "Err: there is no time zone '../../etc/passwd'", "Err: there is no time zone '/etc/localtime'", "Err: there is no time zone 'Europe'",
    "Err: '+25:00' is not an offset like +02:00", "Err: '+2' is not an offset like +02:00", "Err: '+02:60' is not an offset like +02:00",
    "Err: '+18:01' is not an offset like +02:00", "UTC", "UTC", "Err: '+1830' is not an offset like +02:00", "-18:00"
  )

  test("programs without zones don't contain their rules") {
    def sizeOf(body: String): Long =
      val file = Files.createTempFile("jez", "")
      try
        assertEquals(Compiler().compile("test.jez", program(body), BuildMode.Release, file), Right(()))
        Files.size(file)
      finally Files.delete(file)
    assert(sizeOf("print(Date(2026, 1, 1) + 1.days)") < 150000)
  }

  // Texts

  testBody(
    "texts in the forms of ISO 8601",
    """for (t : Vector("2026-12-24", "-0044-03-15", "2026-2-3", "2026-02-29", "2026-13-01", "2026-12-24T10:00", "20261224", "", " 2026-12-24")) show(Date.parse(t))
      |for (t : Vector("18:30", "18:30:15.25", "18:30:15,123456789", "23:59:60", "24:00", "18", "18:30:", "18:30:15.", "18:30:15.1234567891", "18:30Z")) show(Time.parse(t))
      |for (t : Vector("2026-12-24T18:30", "2026-12-24 18:30:01", "2026-12-24", "2026-12-24T18:30Z")) show(DateTime.parse(t))
      |for (t : Vector("2026-12-24T18:30:00Z", "2026-12-24T18:30+01:00", "2026-12-24t18:30:00.5z", "2026-12-24T18:30+0530", "2026-12-24T18:30", "9999-12-31T23:59:59Z")) show(Instant.parse(t))
      |for (t : Vector("2026-07-01T12:00+02:00[Europe/Warsaw]", "2026-07-01T10:00Z[Europe/Warsaw]", "2026-07-01T12:00[Europe/Warsaw]", "2026-07-01T12:00+02:00", "2026-07-01T12:00+01:00[Europe/Warsaw]", "2026-07-01T12:00", "2026-07-01T12:00[]", "2026-07-01T12:00[X/Y]", "2026-10-25T02:30+01:00[Europe/Warsaw]")) show(Zoned.parse(t))"""
  )(
    "2026-12-24", "-0044-03-15", "Err: '2026-2-3' is not a date like 2026-12-24", "Err: '2026-02-29' is wrong: February 2026 has 28 days, not 29",
    "Err: '2026-13-01' is wrong: there is no month 13", "Err: '2026-12-24T10:00' is not a date like 2026-12-24", "Err: '20261224' is not a date like 2026-12-24",
    "Err: '' is not a date like 2026-12-24", "Err: ' 2026-12-24' is not a date like 2026-12-24",
    "18:30", "18:30:15.250", "18:30:15.123456789", "23:59:59", "Err: '24:00' is wrong: there is no hour 24", "Err: '18' is not a time like 18:30",
    "Err: '18:30:' is not a time like 18:30", "Err: '18:30:15.' is not a time like 18:30", "Err: '18:30:15.1234567891' is not a time like 18:30",
    "Err: '18:30Z' is not a time like 18:30",
    "2026-12-24T18:30", "2026-12-24T18:30:01", "Err: '2026-12-24' is not a date and time like 2026-12-24T18:30", "Err: '2026-12-24T18:30Z' is not a date and time like 2026-12-24T18:30",
    "2026-12-24T18:30:00Z", "2026-12-24T17:30:00Z", "2026-12-24T18:30:00.500Z", "2026-12-24T13:00:00Z", "Err: '2026-12-24T18:30' is not a moment like 2026-12-24T17:30:00Z",
    "Err: '9999-12-31T23:59:59Z' is wrong: 9999-12-31T23:59:59+00:00 is not in the years from -9999 to 9999",
    "2026-07-01T12:00+02:00[Europe/Warsaw]", "2026-07-01T12:00+02:00[Europe/Warsaw]", "2026-07-01T12:00+02:00[Europe/Warsaw]", "2026-07-01T12:00+02:00",
    "Err: '2026-07-01T12:00+01:00[Europe/Warsaw]' is wrong: 2026-07-01T12:00 doesn't have the offset +01:00 in Europe/Warsaw",
    "Err: '2026-07-01T12:00' is not a zoned time like 2026-12-24T18:30+01:00[Europe/Warsaw]", "Err: '2026-07-01T12:00[]' is not a zoned time like 2026-12-24T18:30+01:00[Europe/Warsaw]",
    "Err: '2026-07-01T12:00[X/Y]' is wrong: there is no time zone 'X/Y'", "2026-10-25T02:30+01:00[Europe/Warsaw]"
  )

  private val patterns = List(
    "yyyy-MM-dd'T'HH:mm:ss.SSS", "d.M.yy H:m:s", "EEEE, d MMMM yyyy h:mm a", "EEE dd/MMM/yyyy hh 'o''clock' a", "y ''yy'' SSSSSSSSS", "HHmmss yyyyMMdd",
    "yyyy-MM-dd HH:mm:ss xxx", "XXX XX X xx x HH", "dd.MM.yyyy HH:mm VV"
  )
  // Before 1935, the offset had seconds, which java.time leaves out with these patterns.
  private val times = List.fill(40)(Instant.ofEpochSecond(random.between(-1000000000L, 200000000000L), random.nextInt(1000000000)))
  testAgainst(
    "patterns are those of java.time",
    s"""vl zone = Zone("America/St_Johns")
       |for ((s, n) : Vector(${times.map(t => s"(${t.getEpochSecond}L, ${t.getNano})").mkString(", ")})) {
       |  vl at = (Instant.ofSeconds(s) + n.nanoseconds).in(zone)
       |  ${patterns.map(p => s"print(at.format(\"$p\"))").mkString("\n  ")}
       |}"""
  ) {
    for time <- times; pattern <- patterns
    yield DateTimeFormatter.ofPattern(pattern, Locale.ENGLISH).format(time.atZone(ZoneId.of("America/St_Johns")))
  }

  testBody(
    "reading with patterns",
    """show(Date.parse("24.12.2026", "dd.MM.yyyy"))
      |show(Date.parse("4.2.26", "d.M.yy"))
      |show(Date.parse("Thursday, 24 December 2026", "EEEE, d MMMM yyyy"))
      |show(Date.parse("Friday, 24 December 2026", "EEEE, d MMMM yyyy"))
      |show(Date.parse("20261224", "yyyyMMdd"))
      |show(Date.parse("24.12.2026 ", "dd.MM.yyyy"))
      |show(Date.parse("30.02.2026", "dd.MM.yyyy"))
      |show(Time.parse("12:05 AM", "hh:mm a"))
      |show(Time.parse("6:05 PM", "h:mm a"))
      |show(Time.parse("13:05 PM", "h:mm a"))
      |show(DateTime.parse("24/12/2026 18:30:15.250", "dd/MM/yyyy HH:mm:ss.SSS"))
      |show(Zoned.parse("24.12.2026 18:30 Europe/Warsaw", "dd.MM.yyyy HH:mm VV"))
      |show(Zoned.parse("24.12.2026 18:30 +0100", "dd.MM.yyyy HH:mm xx"))
      |vl polish = Names(months = Vector("stycznia", "lutego", "marca", "kwietnia", "maja", "czerwca", "lipca", "sierpnia", "września", "października", "listopada", "grudnia"))
      |print(Date(2026, 12, 24).format("d MMMM yyyy", polish))
      |show(Date.parse("3 września 2026", "d MMMM yyyy", polish))"""
  )(
    "2026-12-24", "2026-02-04", "2026-12-24", "Err: 'Friday, 24 December 2026' has the wrong weekday, because 2026-12-24 is a Thursday", "2026-12-24",
    "Err: '24.12.2026 ' doesn't fit the pattern 'dd.MM.yyyy'", "Err: '30.02.2026' is wrong: February 2026 has 28 days, not 30",
    "00:05", "18:05", "Err: '13:05 PM' is wrong: there is no hour 13 with a half of the day", "2026-12-24T18:30:15.250",
    "2026-12-24T18:30+01:00[Europe/Warsaw]", "2026-12-24T18:30+01:00", "24 grudnia 2026", "2026-09-03"
  )

  private def errorOf(body: String): String =
    val file = Files.createTempFile("jez", "")
    try Compiler().compile("test.jez", program(body), BuildMode.Release, file).fold(identity, _ => "compiled")
    finally Files.delete(file)

  test("wrong patterns are found by the compiler, and else when they are used") {
    val wrong = List(
      ("Date", "format", "YYYY-MM-dd", "'Y' has no meaning in a pattern. Write 'y' for the year"),
      ("Date", "format", "yyyy-MM-DD", "'D' has no meaning in a pattern. Write 'd' for the day"),
      ("Date", "format", "dd.MM.yyyy HH:mm", "a Date has no 'HH'"),
      ("Date", "format", "d 'of MMMM", "a single quote in this pattern isn't closed"),
      ("Date", "format", "yyy", "'yyy' has no meaning in a pattern"),
      ("Date", "format", "MMMMM", "'MMMMM' has no meaning in a pattern"),
      ("Time", "format", "HH:mm dd", "a Time has no 'dd'"),
      ("Time", "format", "HHhmm at", "'t' has no meaning in a pattern. Put text in single quotes"),
      ("DateTime", "format", "HH:mm xxx", "a DateTime has no 'xxx'"),
      ("Zoned", "format", "HH:mm V", "'V' has no meaning in a pattern"),
      ("Date", "parse", "dd.MM", "a Date can't be read without a year"),
      ("Date", "parse", "yyyy-dd", "a Date can't be read without a month"),
      ("Date", "parse", "yyyy MM", "a Date can't be read without a day"),
      ("Time", "parse", "mm:ss", "a Time can't be read without an hour"),
      ("Time", "parse", "hh:mm", "'h' can't be read without 'a'"),
      ("Time", "parse", "HH:mm a", "'H' doesn't go with 'h' or 'a'"),
      ("Zoned", "parse", "yyyy-MM-dd HH:mm", "a Zoned can't be read without an offset or a zone"),
      ("Zoned", "parse", "yyyy-MM-dd HH:mm z", "'z' can't be read, because such names are not unique")
    )
    val values = Map("Date" -> "Date(2026, 1, 1)", "Time" -> "Time(1, 2)", "DateTime" -> "Date(2026, 1, 1).at(Time(1, 2))", "Zoned" -> "Date(2026, 1, 1).startIn(Zone.utc)")
    for (kind, function, pattern, message) <- wrong do
      def call(argument: String) = if function == "format" then s"print(${values(kind)}.format($argument))" else s"show($kind.parse(\"x\", $argument))"
      assert(errorOf(call(s"\"$pattern\"")).linesIterator.next().endsWith(s": $message"), errorOf(call(s"\"$pattern\"")))
      assert(errorOf(call(s"pattern = \"$pattern\"")).linesIterator.next().endsWith(s": $message"), pattern)
      val used = run(program(s"vl pattern = \"$pattern\"\n${call("pattern")}"), BuildMode.Release)
      assertEquals((used.status, used.errors.linesIterator.next().dropWhile(_ != ' ').drop(1)), (1, message))
  }

  // Errors

  test("mixed up lengths and values are errors of the compiler") {
    for (code, message) <- List(
        "Instant.now() + 1.months" -> "expected Duration, found Period",
        "Date(2026, 1, 1) + 1.hours" -> "expected Period, found Duration",
        "1.hours + 1.days" -> "expected Duration, found Period",
        "Instant.now() - 1.months" -> "Period",
        "Date(2026, 1, 1) < Instant.now()" -> "Instant",
        "Date._create(2026, 1, 1)" -> "'Date' has no '_create'",
        "Duration(1, 2)" -> "a Duration can't be created like this",
        "Instant(1)" -> "a Instant can't be created like this",
        "Date(2026, 1)" -> "this call of 'Date' needs a value for 'day'"
      )
    do assert(errorOf(s"print($code)").linesIterator.next().contains(message), errorOf(s"print($code)"))
  }

  test("wrong use stops the program") {
    val programs = List(
      "Date(2026, 2, 30)" -> "February 2026 has 28 days, not 30",
      "Date(2026, 13, 1)" -> "there is no month 13",
      "Date(10000, 1, 1)" -> "the year 10000 is not from -9999 to 9999",
      "Time(24, 0)" -> "there is no hour 24",
      "Time(1, 2, 60)" -> "there is no second 60",
      "Zone(\"Mars/Base\")" -> "there is no time zone 'Mars/Base'",
      "Zone.ofOffset(19.hours)" -> "an offset must have whole seconds and be at most 18 hours",
      "(Date(9999, 12, 31) + 1.days)" -> "this date is not in the years from -9999 to 9999",
      "(Date(9999, 12, 31) + 1.months)" -> "the year 10000 is not from -9999 to 9999",
      "(DateTime(Date(-9999, 1, 1), Time.midnight) - 1.nanoseconds)" -> "this date is not in the years from -9999 to 9999",
      "Instant.ofSeconds(9000000000000L)" -> "this moment is too close to the end of the years from -9999 to 9999, or outside of them",
      "Instant.ofSeconds(9223372036854775807L)" -> "this moment is too close to the end of the years from -9999 to 9999, or outside of them",
      "(2147483647.hours * 2147483647)" -> "this is too long for a Duration",
      "9223372036854775807L.hours" -> "this is too long for a Duration",
      "2147483647.years" -> "this is too long for a Period",
      "(1.hours / 0)" -> "a Duration can't be divided by 0",
      "Time.noon.floor(0.seconds)" -> "the step must be longer than 0 and at most 24 hours"
    )
    for (code, message) <- programs do
      val outcome = run(program(s"print($code)"), BuildMode.Release)
      assertEquals((outcome.status, outcome.output), (1, ""), code)
      assert(outcome.errors.linesIterator.next().matches("test\\.jez:3:\\d+: " + java.util.regex.Pattern.quote(message)), outcome.errors)
  }

  // Clocks

  testBody(
    "clocks",
    """vl start = Instant.now()
      |vl watch = Stopwatch()
      |sleep(30.milliseconds)
      |sleep(-1.seconds)
      |vl first = watch.restart()
      |vl second = watch.elapsed
      |print("${first >= 30.milliseconds} ${first < 20.seconds} ${second < first} ${Instant.now() - start >= 29.milliseconds}")
      |print("${start > Instant.ofSeconds(1700000000L)} ${start.floor(1.hours) <= start} ${Instant.ofMilliseconds(-1L)} ${Instant.epoch}")
      |print("${Instant.ofMilliseconds(1999L).floor(1.seconds)} ${Instant.ofMilliseconds(1999L).floor(250.milliseconds)} ${Instant.ofMilliseconds(-1L).floor(24.hours)}")"""
  )("true true true true", "true true 1969-12-31T23:59:59.999Z 1970-01-01T00:00:00Z", "1970-01-01T00:00:01Z 1970-01-01T00:00:01.750Z 1969-12-31T00:00:00Z")
