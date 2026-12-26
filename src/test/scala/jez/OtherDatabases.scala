package jez

/** What the tests of databases other than PostgreSQL share: queries from code, which become those of the database. */
object OtherDatabases:

  val types: String =
    """|enum Kind { case Tea, Pot }
       |@table("people")
       |record User(id: Int, name: String, age: Int+, city: String, joined: Date)
       |@table("people")
       |record NewUser(name: String, age: Int+, city: String, joined: Date = Date(2026, 1, 2))
       |record OrderItem(id: Int, userId: Int, kind: Kind, price: Decimal, tags: List[String])
       |record Total(city: String, count: Long)
       |record Event(id: Int, at: Instant, here: DateTime, clock: Time, half: Double, isOn: Bool)""".stripMargin

  /** Needs the tables `people`, `order_item` and `event`. */
  val queries: String =
    """|print(db.into[User].insert(NewUser("Ann", Some(30), "Rome")))
       |print(db.into[User].insertAll(Vector(NewUser("Bob", None, "Oslo"), NewUser("Cid", Some(17), "Rome"), NewUser("Dan", Some(50), "Oslo")))?.map(_.id))
       |print(db.insert(User(100, "Eve", Some(41), "Bern", Date(2025, 12, 31))))
       |print(db.insertAll(Vector(OrderItem(1, 1, Kind.Tea, Decimal("2.5"), List("a", "b")), OrderItem(2, 1, Kind.Pot, Decimal("30"), List()), OrderItem(3, 2, Kind.Tea, Decimal("4"), List("b")))))
       |vl least = 18
       |print(db.from[User].where(_.age.exists(_ >= least)).orderBy(_.name).take(10).map(name).all()?)
       |print(db.from[User].where(name == "Ann").first()?)
       |print(db.from[User].where(age == None).map((id, name)).all()?)
       |vl some: Int+ = Some(17)
       |print(db.from[User].where(age == some || name.startsWith("D")).map(_.name).orderBy(name).all()?)
       |print(db.from[User].where(age != some).count()?)
       |vl ids = List(1, 3)
       |print(db.from[User].where(ids.contains(id) && !(city == "Oslo")).orderBy(desc(id)).map(u => (u.name, u.age.getOrElse(0) + 1, "x ${u.name}")).all()?)
       |vl nobody = List[Int]()
       |print(db.from[User].where(nobody.contains(id)).count()?)
       |print(db.from[User].groupBy(city).agg(city, count() as people, max(age), avg(age) as mean).orderBy(desc(people), city).all()?)
       |print(db.from[User].groupBy(city).agg(city, count() as people).where(people > 1L).orderBy(city).all()?)
       |print(db.from[User].agg(count(), min(joined)).one()?)
       |vl both = db.from[User].join(db.from[OrderItem], _.id == _.userId)
       |print(both.where(price > Decimal(3)).map((name, kind, price)).orderBy(price).all()?)
       |print(db.from[User].leftJoin(db.from[OrderItem].where(kind == Kind.Tea), _.id == _.userId).where(_[1].isEmpty).map(_[0].name).orderBy(name).all()?)
       |print(db.from[User].leftJoin(db.from[OrderItem], _.id == _.userId).orderBy(desc(_[1].map(o => o.id)), _[0].id).map(p => (p[0].name, p[1].map(o => o.price))).take(4).all()?)
       |print(both.groupBy(name).agg(name, sum(price) as total, countDistinct(kind)).where(total > Decimal(5)).all()?)
       |print(db.from[User].groupBy(age.map(a => a / 10)).agg(count()).all()?.size)
       |print(db.from[User].map(city).distinct().orderBy(city).all())
       |print(db.from[User].map(city).distinct().count())
       |print(db.from[User].where(id == 1).update(name = "Anna", age = age.map(a => a + 1)))
       |print(db.from[User].where(id == 1).one())
       |print(db.from[User].where(joined.year == 2025).exists())
       |print(db.from[OrderItem].where(tags.contains("b") && price * Decimal(2) < Decimal(10)).orderBy(id).map(u => Total(u.kind match { case Tea => "t"; case Pot => "p" }, 1L)).all())
       |print(db.from[OrderItem].orderBy(id).map((tags.size, id * 7 / 2, id * 7 % 4, id.toDouble / 2.0)).all())
       |print(db.from[User].where(name.contains("n") && name.size == 4 && name.endsWith("na")).map((name.toUpperCase, name.replace("n", "é"))).all())
       |print(db.from[User].where(age.exists(a => a between 1 and 20)).delete())
       |print(db.from[User].orderBy(id).drop(1).take(2).where(id > 0).map(_.id).all())
       |print(db.from[User].orderBy(id).drop(3).map(_.id).all())
       |print(db.from[User].orderBy(id).stream(rows = 2).map(u => u.id).toVector())
       |vl at = Instant.parse("2026-03-04T05:06:07.25Z")?
       |vl event = Event(1, at, DateTime(Date(2026, 3, 4), Time(5, 6, 7, 500000000)), Time(8, 9, 10, 0), 1.5, true)
       |print(db.insert(event))
       |print(db.from[Event].one()? == event)
       |print(db.from[Event].where(_.at == at).count())
       |print(db.from[Event].where(e => e.at < at + 1.milliseconds && e.isOn).map((here.year, here.month, half.toLong)).all())""".stripMargin

  val shown: List[String] = List(
    "Ok(User(1, Ann, Some(30), Rome, 2026-01-02))",
    "Vector(2, 3, 4)",
    "Ok(1)",
    "Ok(3)",
    "Vector(Ann, Dan, Eve)",
    "Some(User(1, Ann, Some(30), Rome, 2026-01-02))",
    "Vector((2, Bob))",
    "Vector(Cid, Dan)",
    "4",
    "Vector((Cid, 18, x Cid), (Ann, 31, x Ann))",
    "0",
    "Vector((Oslo, 2, Some(50), Some(50.0)), (Rome, 2, Some(30), Some(23.5)), (Bern, 1, Some(41), Some(41.0)))",
    "Vector((Oslo, 2), (Rome, 2))",
    "(5, 2025-12-31)",
    "Vector((Bob, Tea, 4), (Ann, Pot, 30))",
    "Vector(Cid, Dan, Eve)",
    "Vector((Bob, Some(4)), (Ann, Some(30)), (Ann, Some(2.5)), (Cid, None))",
    "Vector((Ann, 32.5, 2))",
    "5",
    "Ok(Vector(Bern, Oslo, Rome))",
    "Ok(3)",
    "Ok(1)",
    "Ok(User(1, Anna, Some(31), Rome, 2026-01-02))",
    "Ok(true)",
    "Ok(Vector(Total(t, 1), Total(t, 1)))",
    "Ok(Vector((2, 3, 3, 0.5), (0, 7, 2, 1.0), (1, 10, 1, 1.5)))",
    "Ok(Vector((ANNA, Aééa)))",
    "Ok(1)",
    "Ok(Vector(2, 4))",
    "Ok(Vector(100))",
    "Ok(Vector(1, 2, 4, 100))",
    "Ok(1)",
    "true",
    "Ok(1)",
    "Ok(Vector((2026, 3, 1)))"
  )
