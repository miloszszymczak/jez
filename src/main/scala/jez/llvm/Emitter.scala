package jez.llvm

import java.nio.charset.StandardCharsets.UTF_8

import scala.collection.mutable

import jez.core.*

/** Turns a program tree into LLVM's text format. The tree must have passed
  * [[jez.core.Checker]].
  */
object Emitter:

  /** With `checkMemory`, all memory goes through functions in `runtime.c` that find mistakes.
    * A `sanitizer` of clang, such as `thread` or `address`, looks at all functions.
    */
  def emit(counted: Program, checkMemory: Boolean = false, threads: Threads = Threads.One, sanitizer: Option[String] = None, reuses: Boolean = true, verifies: Boolean = false, locates: Boolean = false): String =
    val texts = Texts(threads)
    val places = Option.when(locates)(Places())
    val layouts = Layouts(counted, threads)
    val program = if reuses then Reuse.insert(counted, layouts.roomFor) else counted
    val problems = if verifies then Leftovers.rooms(program) else Nil
    if problems.nonEmpty then throw IllegalStateException(problems.map(problem => s"after Reuse: $problem").mkString("\n"))
    def emitter = FunctionEmitter(program, layouts, texts, checkMemory, threads, places)
    val functions = program.functions.map(f => emitter.emit(f))
    val counting = List(ownAccess(threads), references(threads), freeLists(threads), emitter.freeing) ++ Option.when(!threads.isOne)(emitter.sharing)
    val externals = program.externals.map { external =>
      def shown(tpe: Type) = if tpe == Type.Bool then "i1 zeroext" else layouts.typeName(tpe)
      val result = external.result match
        case Type.Bool => "zeroext i1"
        case Type.Unit => "void"
        case other     => layouts.typeName(other)
      s"declare $result @${external.name}(${external.params.map(shown).mkString(", ")})${if external.stops then " cold noreturn" else ""}\n"
    }
    val all = (List(layouts.definitions) ++ functions ++ counting ++ List(entryPoint(program, layouts, emitter, threads), texts.definitions, externals.mkString, declarations, metadata) ++ places.map(_.definitions)).mkString("\n")
    sanitizer.fold(all) { name =>
      all.linesIterator.map(line => if line.startsWith("define ") then s"${line.stripSuffix(" {")} sanitize_$name {" else line).mkString("\n")
    }

  /** Tells LLVM that writing an element of an array never changes the length
    * of one or a field of data on the heap, so that loops don't have to read
    * these again. The same goes for elements of different basic types. Data in
    * place can hold any of them.
    */
  private val metadata: String =
    """!0 = !{!"jez"}
      |!1 = !{!"length", !0}
      |!2 = !{!"element", !0}
      |!3 = !{!1, !1, i64 0}
      |!4 = !{!2, !2, i64 0}
      |!5 = !{i32 0, i32 -2147483648}
      |!6 = !{!"reference", !2}
      |!7 = !{!6, !6, i64 0}
      |!8 = !{!"int32", !2}
      |!9 = !{!8, !8, i64 0}
      |!10 = !{!"int64", !2}
      |!11 = !{!10, !10, i64 0}
      |!12 = !{!"float32", !2}
      |!13 = !{!12, !12, i64 0}
      |!14 = !{!"float64", !2}
      |!15 = !{!14, !14, i64 0}
      |!16 = !{!"branch_weights", i32 2000, i32 1}
      |!17 = !{}
      |!18 = !{!"field", !0}
      |!19 = !{!18, !18, i64 0}
      |!20 = !{!"branch_weights", i32 1, i32 2000}
      |""".stripMargin
  private[llvm] val divisions = Set(BinaryOp.WrappingDiv, BinaryOp.Rem, BinaryOp.UnsignedDiv, BinaryOp.UnsignedRem)
  private[llvm] val lengthTag = "!tbaa !3"
  private[llvm] val fieldTag = "!tbaa !19"
  private[llvm] def elementTag(isReference: Boolean, element: Type): String =
    val number = element match
      case _ if isReference => 7
      case Type.Int32       => 9
      case Type.Int64       => 11
      case Type.Float32     => 13
      case Type.Float64     => 15
      case _                => 4
    s"!tbaa !$number"

  /** Where the elements of an array and the bytes of a text start. Before them are the reference count, the number
    * that tells `jez_free` what this is, the length, and the capacity of an array or the number of characters of a text.
    */
  private[llvm] val headerSize = 16

  /** The C `main` that the operating system starts. An `Int64` result of the
    * entry function becomes the exit status, of which Unix keeps only the
    * lowest 8 bits. The globals get their values first, and give them up at the end.
    */
  private def entryPoint(program: Program, layouts: Layouts, emitter: FunctionEmitter, threads: Threads): String =
    val entry = symbol(program.entry)
    val before = emitter.starting
    val after = emitter.ending
    val body =
      if program.functions.exists(f => f.name == program.entry && f.result == Type.Unit) then
        s"""  %result = call {} $entry()
           |  %status = add i32 0, 0
           |""".stripMargin
      else
        s"""  %result = call i64 $entry()
           |  %status = trunc i64 %result to i32
           |""".stripMargin
    val globals = program.globals.map { g =>
      // Null until the thread first reads it.
      if g.isOwn && !threads.isOne then s"${global(g.name)} = internal thread_local global ptr null\n"
      else s"${global(g.name)} = internal global ${layouts.typeName(g.tpe)} ${layouts.blank(g.tpe)}\n"
    }
    val start = s"define i32 @main(i32 %count, ptr %arguments) {\nentry:\n  call void @jez_start(i32 %count, ptr %arguments)\n$before"
    if threads.isOne then s"${globals.mkString}$start$body$after  ret i32 %status\n}\n"
    else
      s"""${globals.mkString}define internal i32 @jez_body() {
         |$body  ret i32 %status
         |}
         |
         |define void @jez_run_task(ptr %task) {
         |${program.taskRunner.fold("")(name => s"  call {} ${symbol(name)}(ptr %task)\n")}  ret void
         |}
         |
         |define void @jez_give_up_own() {
         |entry:
         |${emitter.endingThread}  ret void
         |}
         |
         |$start  %status = call i32 @jez_run(ptr @jez_body)
         |  call void @jez_give_up_own()
         |$after  ret i32 %status
         |}
         |""".stripMargin

  /** LLVM's own functions, and those in `runtime.c`. */
  private val declarations: String =
    val checked =
      for op <- List("sadd", "ssub", "smul", "uadd", "usub", "umul"); size <- List("i32", "i64")
      yield s"declare {$size, i1} @llvm.$op.with.overflow.$size($size, $size)"
    val toWhole =
      for op <- List("fptosi", "fptoui"); to <- List("i32", "i64"); (from, name) <- List("float" -> "f32", "double" -> "f64")
      yield s"declare $to @llvm.$op.sat.$to.$name($from)"
    val runtime = List(
      "declare i32 @llvm.cttz.i32(i32, i1)",
      "declare void @jez_write_text(ptr, i64)",
      "declare void @jez_write_bool(i1 zeroext)",
      "declare void @jez_write_int64(i64)",
      "declare void @jez_write_uint64(i64)",
      "declare void @jez_write_float16(float)",
      "declare void @jez_write_identity(ptr)",
      "declare void @jez_write_float32(float)",
      "declare void @jez_write_float64(double)",
      "declare void @jez_start(i32, ptr)",
      "declare void @jez_stop(ptr, i64) cold noreturn",
      "declare void @jez_stop_at_index(ptr, i64, i32, i32) cold noreturn",
      "declare noalias nonnull ptr @jez_new_array(i64, i64, i32, i32)",
      "declare nonnull ptr @jez_grow_array(ptr, i64) cold",
      "declare void @jez_release_sized(ptr, i64)",
      "declare noalias nonnull ptr @jez_allocate(i64)",
      "declare void @jez_release(ptr)",
      "declare noalias nonnull ptr @jez_refill(i64) cold",
      "declare void @jez_grow_dead() cold",
      "declare void @jez_return(ptr, i64)",
      "declare void @jez_set_aside(i64) cold",
      "declare void @jez_set_all_aside() cold",
      "declare i32 @jez_run(ptr)"
    )
    (checked ++ toWhole ++ runtime).mkString("", "\n", "\n")

  /** Objects of up to 256 bytes have a size class for every 16 bytes. `runtime.c` relies on this. */
  private[llvm] val largestClass = 16

  /** Counts references. An odd address is no reference but a case without
    * fields, which needs no memory. `jez_give_up` is for references inside data
    * that is being freed. It only remembers what else has to be freed, so that
    * freeing long chains of data doesn't recurse.
    */
  private def references(threads: Threads): String =
    def change(name: String, by: Int, whenZero: String): String =
      val zeroTest =
        if whenZero.isEmpty then "  br label %done"
        else
          s"""  %is_dead = icmp eq i32 %new, 0
             |  br i1 %is_dead, label %dead, label %done
             |dead:
             |  call void $whenZero(ptr %data)
             |  br label %done""".stripMargin
      val old =
        if threads.isOne then "  %old = load i32, ptr %data"
        else
          val shared =
            if whenZero.isEmpty then "  call void @jez_keep_shared(ptr %data)\n  br label %done"
            else "  %was_last = call zeroext i1 @jez_drop_shared(ptr %data)\n  br i1 %was_last, label %dead, label %done"
          s"""  %old = load atomic i32, ptr %data monotonic, align 4
             |  %is_own = icmp sgt i32 %old, 0
             |  br i1 %is_own, label %own, label %shared, !prof !16
             |shared:
             |$shared
             |own:""".stripMargin
      s"""define internal void $name(ptr %data) alwaysinline {
         |  %address = ptrtoint ptr %data to i64
         |  %is_plain = trunc i64 %address to i1
         |  br i1 %is_plain, label %done, label %counted
         |counted:
         |$old
         |  %new = add i32 %old, $by
         |  store i32 %new, ptr %data
         |$zeroTest
         |done:
         |  ret void
         |}
         |""".stripMargin
    List(
      change("@jez_keep", 1, ""),
      change("@jez_drop", -1, "@jez_free"),
      change("@jez_give_up", -1, "@jez_push_dead"),
      s"""define internal void @jez_push_dead(ptr %data) alwaysinline {
         |${ownData(threads)}
         |  %top_place = ${ownField(threads, deadTop)}
         |  %end_place = ${ownField(threads, deadEnd)}
         |  %top = load ptr, ptr %top_place
         |  %end = load ptr, ptr %end_place
         |  %is_full = icmp eq ptr %top, %end
         |  br i1 %is_full, label %grow, label %push
         |grow:
         |  call void @jez_grow_dead()
         |  br label %push
         |push:
         |  %place = load ptr, ptr %top_place
         |  store ptr %data, ptr %place
         |  %next = getelementptr inbounds ptr, ptr %place, i64 1
         |  store ptr %next, ptr %top_place
         |  ret void
         |}
         |""".stripMargin
    ).mkString("\n") + (if threads.isOne then "" else sharedReferences)

  /** Counts references to data that several threads use. The count goes down
    * from -1, so that its sign never changes. Whoever gives up the last
    * reference leaves -1 behind, which tells `jez_free` where the memory belongs.
    */
  private val sharedReferences: String =
    s"""
       |define internal void @jez_keep_shared(ptr %data) noinline {
       |  %seen = load atomic i32, ptr %data monotonic, align 4
       |  %is_constant = icmp slt i32 %seen, ${Threads.lastConstant}
       |  br i1 %is_constant, label %done, label %counted
       |counted:
       |  %old = atomicrmw sub ptr %data, i32 1 monotonic
       |  br label %done
       |done:
       |  ret void
       |}
       |
       |define zeroext i1 @jez_drop_shared(ptr %data) noinline {
       |  %seen = load atomic i32, ptr %data monotonic, align 4
       |  %is_constant = icmp slt i32 %seen, ${Threads.lastConstant}
       |  br i1 %is_constant, label %done, label %counted
       |counted:
       |  %old = atomicrmw add ptr %data, i32 1 acq_rel
       |  %was_last = icmp eq i32 %old, -1
       |  br i1 %was_last, label %dead, label %done
       |dead:
       |  store i32 -1, ptr %data
       |  ret i1 true
       |done:
       |  ret i1 false
       |}
       |
       |define internal void @jez_mark(ptr %data) alwaysinline {
       |  %address = ptrtoint ptr %data to i64
       |  %is_plain = trunc i64 %address to i1
       |  br i1 %is_plain, label %done, label %counted
       |counted:
       |  %old = load atomic i32, ptr %data monotonic, align 4
       |  %is_own = icmp sgt i32 %old, 0
       |  br i1 %is_own, label %own, label %done
       |own:
       |  %new = sub i32 0, %old
       |  store i32 %new, ptr %data
       |  call void @jez_push_dead(ptr %data)
       |  br label %done
       |done:
       |  ret void
       |}
       |""".stripMargin

  /** The start of what `runtime.c` calls `Own`: the free lists, and then where the dead objects start, where they end, and where their room ends, with gaps between them. */
  private val ownType = s"%jez_own = type { [${largestClass + 1} x ptr], ptr, ptr, ptr, ptr, ptr, [${largestClass + 1} x i32] }"
  private[llvm] val (deadStart, deadTop, deadEnd, freed) = (1, 3, 5, 6)

  /** A line that puts the address of the thread's data into `%own`, for `ownField`. */
  private[llvm] def ownData(threads: Threads): String =
    if threads.isOne then "" else "  %own = call ptr @jez_own_data()"

  private[llvm] def ownField(threads: Threads, index: Int): String =
    s"getelementptr inbounds %jez_own, ptr ${if threads.isOne then "@jez_own" else "%own"}, i32 0, i32 $index"

  /** Where the data of a thread is. LLVM reads it only once in a function, because it never changes in there. */
  private def ownAccess(threads: Threads): String =
    if threads.isOne then s"$ownType\n@jez_own = external global %jez_own\n"
    else if Threads.hasSlots then
      s"""$ownType
         |@jez_own_offset = external global i64
         |define internal ptr @jez_own_data() alwaysinline {
         |  %register = call i64 asm "mrs $$0, TPIDRRO_EL0", "=r"()
         |  %slots = and i64 %register, -8
         |  %offset = load i64, ptr @jez_own_offset, !invariant.load !17
         |  %address = add i64 %slots, %offset
         |  %place = inttoptr i64 %address to ptr
         |  %data = load ptr, ptr %place, !invariant.load !17
         |  ret ptr %data
         |}
         |""".stripMargin
    else
      s"""$ownType
         |@jez_own = external thread_local global %jez_own
         |define internal ptr @jez_own_data() alwaysinline {
         |  ret ptr @jez_own
         |}
         |""".stripMargin

  /** Hands out and takes back the memory of small objects. Each size class has
    * a list of free objects, linked through their first bytes.
    */
  private def freeLists(threads: Threads): String =
    s"""define internal ptr @jez_new(i64 %class) alwaysinline {
       |${ownData(threads)}
       |  %lists = ${ownField(threads, 0)}
       |  %list = getelementptr inbounds ptr, ptr %lists, i64 %class
       |  %first = load ptr, ptr %list
       |  %is_empty = icmp eq ptr %first, null
       |  br i1 %is_empty, label %refill, label %take
       |refill:
       |  %fresh = call ptr @jez_refill(i64 %class)
       |  ret ptr %fresh
       |take:
       |  %next = load ptr, ptr %first
       |  store ptr %next, ptr %list
       |  ret ptr %first
       |}
       |
       |define internal void @jez_recycle(ptr %data, i64 %class) alwaysinline {
       |${ownData(threads)}
       |  %lists = ${ownField(threads, 0)}
       |  %list = getelementptr inbounds ptr, ptr %lists, i64 %class
       |  %first = load ptr, ptr %list
       |  store ptr %first, ptr %data
       |  store ptr %data, ptr %list
       |${if threads.isOne then "" else countFreed(threads)}  ret void
       |}
       |""".stripMargin

  /** Counts a freed object, so that `jez_set_aside` can sort long lists by where the objects are. */
  private def countFreed(threads: Threads): String =
    s"""  %all_freed = ${ownField(threads, freed)}
       |  %freed = getelementptr inbounds i32, ptr %all_freed, i64 %class
       |  %before = load i32, ptr %freed
       |  %count = add i32 %before, 1
       |  store i32 %count, ptr %freed
       |  %most = udiv i64 65536, %class
       |  %least = trunc i64 %most to i32
       |  %is_short = icmp slt i32 %count, %least
       |  br i1 %is_short, label %done, label %aside, !prof !16
       |aside:
       |  call void @jez_set_aside(i64 %class)
       |  br label %done
       |done:
       |""".stripMargin

  /** The prefix keeps program functions apart from `main` and the C library. */
  private[llvm] def symbol(name: String): String = s"@\"jez.${escaped(name)}\""

  private[llvm] def global(name: String): String = symbol(s"value $name")

  private[llvm] def escaped(text: String): String =
    text.getBytes(UTF_8).map { byte =>
      val char = (byte & 0xff).toChar
      if char < 128 && (char.isLetterOrDigit || char == '_' || char == '.') then char.toString
      else f"\\${byte & 0xff}%02X"
    }.mkString

/** How data is laid out in LLVM.
  *
  * Data in place is an LLVM struct. Fields of different cases share a slot if
  * their types allow it. Slots that the current case doesn't use hold a value
  * without references, so that counting doesn't have to look at the case. If
  * there are several cases, the struct also has the case's index. It doesn't need
  * one if only one case has fields, and one of these has values that never
  * occur. Those stand for the other cases then. So an optional string takes no
  * more than a string.
  *
  * Boxed data is an address of a struct with the reference count, the case's
  * number and the fields. The number is unique in the program. Observed data
  * also has the address of its link, once there is a weak reference to it. That
  * is an object with the address of the data, or null when the data is freed. A
  * weak reference is a reference to the link.
  *
  * What needs the largest alignment comes first in both, so that there are no gaps.
  */
private final class Layouts(program: Program, threads: Threads):
  import Emitter.escaped

  /** Values that a type never uses. They are at `path` inside it, where `used` and all larger numbers never
    * occur. That is a whole number of the type `whole`, or a reference, for which `plainAddress` gives the number.
    */
  final case class Spare(path: List[Int], whole: Option[Type], used: Int):
    def tpe: String = whole.fold("ptr")(typeName)

    def value(number: Int): String = whole match
      case None      => plainAddress(used + number)
      case Some(tpe) => wholeConstant(used + number, tpe)

    /** What is left if `count` more numbers are in use, unless there are too few. */
    def using(count: Int): Option[Spare] =
      val fits = whole match
        case Some(Type.Int8)  => used + count <= 0x100
        case Some(Type.Int16) => used + count <= 0x10000
        case _                => true
      Option.when(fits)(copy(used = used + count))

  /** How data in place tells which case it has. */
  enum Choice:
    case One
    case Index(tpe: Type)

    /** All cases but `full` have no fields, and are numbers of `spare` in the order of their indexes. */
    case ByValue(full: Int, spare: Spare)

  /** `order` has the slots in the order of memory, with `indexSlot` for the case's index. */
  final case class InPlace(slots: List[Type], slotOf: List[List[Int]], choice: Choice, order: List[Int], spare: Option[Spare]):
    private val positions = order.zipWithIndex.toMap
    def positionOf(slot: Int): Int = positions(slot)

  private val indexSlot = -1

  private val inPlace = mutable.Map.empty[String, InPlace]

  /** The number of the first case of each boxed layout. */
  private val firstNumbers: Map[String, Int] =
    val boxed = program.layouts.filter(_.boxed)
    boxed.map(_.name).zip(boxed.scanLeft(1)(_ + _.cases.length)).toMap

  def layout(tpe: Type): Layout = tpe match
    case Type.Data(name) => program.layout(name).get
    case other           => throw IllegalArgumentException(s"$other has no layout")

  def number(layout: Layout, caseIndex: Int): Int = firstNumbers(layout.name) + caseIndex

  /** Texts always have the number 0, which `runtime.c` relies on. */
  private val firstArray = program.layouts.filter(_.boxed).map(_.cases.length).sum + 1
  def arrayNumber(element: Type): Int = firstArray + program.arrays.indexOf(element)

  val linkNumber: Int = firstArray + program.arrays.length

  def typeName(tpe: Type): String = tpe match
    case Type.Unit    => "{}"
    case Type.Bool    => "i1"
    case Type.Int8    => "i8"
    case Type.Int16   => "i16"
    case Type.Int32   => "i32"
    case Type.Int64   => "i64"
    case Type.Float16 => "half"
    case Type.Float32 => "float"
    case Type.Float64 => "double"
    case Type.Array(_) | Type.Text | Type.Weak(_) => "ptr"
    case Type.Data(name) => if layout(tpe).boxed then "ptr" else s"%\"jez.${escaped(name)}\""

  def boxName(layout: Layout, caseIndex: Int): String = s"%\"jez.${escaped(layout.name)}.$caseIndex\""

  def inPlace(layout: Layout): InPlace = inPlace.getOrElseUpdate(layout.name, {
    val slots = mutable.ListBuffer.empty[Type]
    val slotOf = layout.cases.map { fields =>
      val taken = mutable.Set.empty[Int]
      fields.map { field =>
        val free = slots.indices.find(i => !taken(i) && typeName(slots(i)) == typeName(field))
        val slot = free.getOrElse {
          slots += field
          slots.length - 1
        }
        taken += slot
        slot
      }
    }
    def arranged(index: Option[Type]): List[Int] =
      val members = index.map(tpe => indexSlot -> sizeOf(tpe)).toList ++ slots.indices.map(slot => slot -> sizeOf(slots(slot)))
      members.sortBy(-_._2._2).map(_._1)
    def spareIn(slot: Int, order: List[Int]): Option[Spare] =
      spareOf(slots(slot)).map(spare => spare.copy(path = order.indexOf(slot) :: spare.path))

    val count = layout.cases.length
    val plain = arranged(None)
    val byValue = layout.cases.indices.filter(layout.cases(_).exists(sizeOf(_)._1 > 0)).toList match
      case List(full) if count > 1 =>
        slotOf(full).flatMap(spareIn(_, plain)).flatMap(spare => spare.using(count - 1).map(left => Choice.ByValue(full, spare) -> left)).headOption
      case _ => None
    byValue match
      case Some((choice, left)) => InPlace(slots.toList, slotOf, choice, plain, Some(left))
      case None if count <= 1   => InPlace(slots.toList, slotOf, Choice.One, plain, slots.indices.flatMap(spareIn(_, plain)).headOption)
      case None =>
        val possible = List(Type.Int8, Type.Int16, Type.Int32).drop(if count <= 0x100 then 0 else if count <= 0x10000 then 1 else 2)
        def size(index: Type) = structSize((index :: slots.toList).map(sizeOf).sortBy(-_._2))._1
        // The processor works faster with 32 bits, so the index takes them if they would only be a gap.
        val index = possible.filter(size(_) == size(possible.head)).last
        val order = arranged(Some(index))
        InPlace(slots.toList, slotOf, Choice.Index(index), order, Some(Spare(List(order.indexOf(indexSlot)), Some(index), count)))
  })

  /** LLVM reads small whole numbers with a sign. */
  def wholeConstant(value: Int, tpe: Type): String = tpe match
    case Type.Int8  => value.toByte.toString
    case Type.Int16 => value.toShort.toString
    case _          => value.toString

  private def spareOf(tpe: Type): Option[Spare] = tpe match
    case Type.Array(_) | Type.Text | Type.Weak(_) => Some(Spare(Nil, None, 0))
    case Type.Data(_) =>
      val data = layout(tpe)
      if data.boxed then Some(Spare(Nil, None, data.cases.lastIndexWhere(_.isEmpty) + 1)) else inPlace(data).spare
    case _ => None

  /** The members of the struct for data in place, in the order of memory. */
  private def members(shape: InPlace): List[Type] = shape.order.map { slot =>
    shape.choice match
      case Choice.Index(tpe) if slot == indexSlot => tpe
      case _                                      => shape.slots(slot)
  }

  def indexPosition(shape: InPlace): Int = shape.positionOf(indexSlot)

  /** For each field of boxed data, and then for its link, the position in the struct. */
  private def boxPositions(layout: Layout, caseIndex: Int): List[Int] =
    val alignments = layout.cases(caseIndex).map(sizeOf(_)._2) ++ Option.when(layout.isObserved)(8)
    val order = alignments.indices.sortBy(-alignments(_))
    alignments.indices.map(order.indexOf(_) + 2).toList

  private val boxPositionsOf = mutable.Map.empty[(String, Int), List[Int]]
  def boxPosition(layout: Layout, caseIndex: Int, field: Int): Int =
    boxPositionsOf.getOrElseUpdate((layout.name, caseIndex), boxPositions(layout, caseIndex))(field)

  /** The size and the alignment in bytes, which are the same on all 64-bit systems that jez runs on. */
  def sizeOf(tpe: Type): (Int, Int) = tpe match
    case Type.Unit                 => (0, 1)
    case Type.Bool | Type.Int8     => (1, 1)
    case Type.Int16 | Type.Float16 => (2, 2)
    case Type.Int32 | Type.Float32 => (4, 4)
    case Type.Int64 | Type.Float64 => (8, 8)
    case Type.Array(_) | Type.Text | Type.Weak(_) => (8, 8)
    case Type.Data(_) =>
      val data = layout(tpe)
      if data.boxed then (8, 8)
      else
        structSize(members(inPlace(data)).map(sizeOf))

  private def structSize(fields: List[(Int, Int)]): (Int, Int) =
    def roundUp(size: Int, alignment: Int) = (size + alignment - 1) / alignment * alignment
    val end = fields.foldLeft(0) { case (offset, (size, alignment)) => roundUp(offset, alignment) + size }
    val alignment = fields.map(_._2).maxOption.getOrElse(1)
    (roundUp(end, alignment), alignment)

  /** The bytes that a case takes on the heap. */
  def boxSize(layout: Layout, caseIndex: Int): Int =
    val fields = layout.cases(caseIndex).map(sizeOf) ++ Option.when(layout.isObserved)((8, 8))
    structSize((4, 4) :: (4, 4) :: fields.sortBy(-_._2))._1.max(16)

  /** The memory that data of a case gets, if it lives on the heap and could leave its memory to other data. */
  def roomFor(name: String, caseIndex: Int): Option[Int] =
    val layout = program.layout(name).get
    Option.when(layout.boxed && !layout.isObserved && layout.cases(caseIndex).nonEmpty)((boxSize(layout, caseIndex) + 15) / 16 * 16)

  /** A constant of this type that holds no references. */
  def blank(tpe: Type): String = tpe match
    case Type.Data(_) =>
      val data = layout(tpe)
      if data.boxed then plainAddress(0)
      else
        members(inPlace(data)).map(member => s"${typeName(member)} ${blank(member)}").mkString("{ ", ", ", " }")
    case Type.Array(_) | Type.Text | Type.Weak(_) => plainAddress(0)
    case _                         => "zeroinitializer"

  /** What stands for a case without fields in boxed data. */
  def plainAddress(caseIndex: Int): String = s"inttoptr (i64 ${caseIndex * 2L + 1} to ptr)"

  def definitions: String =
    program.layouts.flatMap { layout =>
      if layout.boxed then
        layout.cases.zipWithIndex.collect {
          case (fields, index) if fields.nonEmpty =>
            val types = (fields.map(typeName) ++ Option.when(layout.isObserved)("ptr")).zipWithIndex.sortBy((_, field) => boxPosition(layout, index, field)).map(_._1)
            s"${boxName(layout, index)} = type { ${("i32" :: "i32" :: types).mkString(", ")} }\n"
        }
      else
        List(s"${typeName(Type.Data(layout.name))} = type { ${members(inPlace(layout)).map(typeName).mkString(", ")} }\n")
    }.mkString + s"%jez_link = type { i32, i32, ptr }\n@jez_link_to_nothing = internal global %jez_link { i32 ${threads.constantReferences}, i32 $linkNumber, ptr null }, align 16\n"

/** The constant texts of a program, each stored once. */
private final class Texts(threads: Threads):
  private val names = mutable.LinkedHashMap.empty[String, String]
  private val objects = mutable.LinkedHashMap.empty[String, String]

  /** A text as an object. The program itself holds one reference to it, so it is never freed. */
  def constant(text: String): String = objects.getOrElseUpdate(text, s"@object${objects.size}")

  /** The address and the length in bytes, as call arguments. */
  def arguments(text: String): String =
    val name = names.getOrElseUpdate(text, s"@text${names.size}")
    s"ptr $name, i64 ${text.getBytes(UTF_8).length}"

  def definitions: String =
    names.map { (text, name) =>
      s"$name = private unnamed_addr constant [${text.getBytes(UTF_8).length} x i8] c\"${Emitter.escaped(text)}\"\n"
    }.mkString + objects.map { (text, name) =>
      val bytes = text.getBytes(UTF_8).length
      val fields = s"i32 ${threads.constantReferences}, i32 0, i32 $bytes, i32 ${text.codePointCount(0, text.length)}, [$bytes x i8] c\"${Emitter.escaped(text)}\""
      s"$name = internal global { i32, i32, i32, i32, [$bytes x i8] } { $fields }, align 16\n"
    }.mkString

/** Tells LLVM where loops are in the source, so that it can name them in its remarks. This is no information for a debugger. */
private final class Places:
  private val files = mutable.LinkedHashMap.empty[String, Int]
  private val lines = List.newBuilder[String]
  private var last = 100

  private def next(): Int =
    last += 1
    last

  /** The mark for the end of a loop. */
  def of(place: Place): String =
    val function = files.getOrElseUpdate(place.file, {
      val (file, unit, function) = (next(), next(), next())
      val name = place.file.flatMap(c => if c == '"' || c == '\\' || c < ' ' then f"\\${c.toInt}%02X" else c.toString)
      lines += s"!$file = !DIFile(filename: \"$name\", directory: \"\")"
      lines += s"!$unit = distinct !DICompileUnit(language: DW_LANG_C, file: !$file, isOptimized: true, runtimeVersion: 0, emissionKind: NoDebug)"
      lines += s"!$function = distinct !DISubprogram(name: \"jez\", scope: !$file, file: !$file, line: 1, unit: !$unit, spFlags: DISPFlagDefinition)"
      units += unit
      function
    })
    val (loop, location) = (next(), next())
    lines += s"!$loop = distinct !{!$loop, !$location}"
    lines += s"!$location = !DILocation(line: ${place.line}, column: ${place.column}, scope: !$function)"
    s", !llvm.loop !$loop"
  private val units = List.newBuilder[Int]

  def definitions: String =
    val version = next()
    val found = units.result()
    val all = if found.isEmpty then Nil else List(s"!llvm.dbg.cu = !{${found.map(unit => s"!$unit").mkString(", ")}}")
    (all ++ List(s"!llvm.module.flags = !{!$version}", s"!$version = !{i32 2, !\"Debug Info Version\", i32 3}") ++ lines.result()).mkString("", "\n", "\n")

private final class FunctionEmitter(program: Program, layouts: Layouts, texts: Texts, checkMemory: Boolean, threads: Threads, places: Option[Places]):
  import Emitter.symbol
  import layouts.typeName

  /** An LLVM operand: a constant or a register, with its type. */
  private case class Value(text: String, tpe: Type):
    def typed: String = s"${typeName(tpe)} $text"

  private enum Local:
    case Fixed(value: Value)

    /** Lives in memory at `address`. LLVM moves it to registers. */
    case Mutable(address: String, tpe: Type)

  private type Locals = Map[String, Local]

  private val unit = Value("zeroinitializer", Type.Unit)
  private val resultTypes = program.functions.map(f => f.name -> f.result).toMap
  private val externals = program.externals.map(e => e.name -> e).toMap
  private val out = StringBuilder()

  /** Memory is reserved at the start of the function, so that loops don't reserve it again. */
  private val reservations = StringBuilder()
  private var nextId = 0
  private var currentBlock = "entry"

  def emit(function: Function): String =
    val params = function.params.zipWithIndex.map((p, i) => p.name -> Value(s"%p$i", p.tpe))
    val signature = params.map((_, value) => value.typed).mkString(", ")
    val result = expr(function.body, params.map((name, value) => name -> Local.Fixed(value)).toMap)
    line(s"ret ${result.typed}")
    s"define internal ${typeName(function.result)} ${symbol(function.name)}($signature) {\nentry:\n$reservations$out}\n"

  private val ownGlobals = if threads.isOne then Map.empty else program.globals.filter(_.isOwn).map(g => g.name -> g).toMap

  /** Gives the globals their values. Those that each thread has for itself get one when a thread first reads them. */
  def starting: String = part {
    for global <- program.globals if !ownGlobals.contains(global.name) do
      val value = expr(Expr.Call(global.start, Nil), Map.empty)
      line(s"store ${value.typed}, ptr ${Emitter.global(global.name)}")
      if !threads.isOne then eachReference(value)(reference => line(s"call void @jez_share(ptr $reference)"))
  }

  /** Gives up what the globals hold. */
  def ending: String = part {
    for global <- program.globals.reverse if program.isCounted(global.tpe) && !ownGlobals.contains(global.name) do
      expr(Expr.Drop(Expr.Global(global.name, global.tpe)), Map.empty)
  }

  /** Gives up what the globals of a thread hold. */
  def endingThread: String = part {
    for global <- ownGlobals.values do
      val id = freshId()
      val value = register(global.tpe, s"load ptr, ptr ${Emitter.global(global.name)}")
      line(s"%unused$id = icmp eq ptr ${value.text}, null")
      line(s"br i1 %unused$id, label %ended$id, label %used$id")
      startBlock(s"used$id")
      line(s"call void @jez_drop(${value.typed})")
      line(s"br label %ended$id")
      startBlock(s"ended$id")
  }

  private def ownGlobal(global: Global): Value =
    val id = freshId()
    val found = register(global.tpe, s"load ptr, ptr ${Emitter.global(global.name)}")
    val before = currentBlock
    line(s"%unused$id = icmp eq ptr ${found.text}, null")
    line(s"br i1 %unused$id, label %start$id, label %started$id")
    startBlock(s"start$id")
    val made = expr(Expr.Call(global.start, Nil), Map.empty)
    line(s"store ${made.typed}, ptr ${Emitter.global(global.name)}")
    line(s"br label %started$id")
    startBlock(s"started$id")
    register(global.tpe, s"phi ptr [ ${found.text}, %$before ], [ ${made.text}, %start$id ]")

  private def part(emit: => Unit): String =
    out.clear()
    emit
    out.toString

  private def expr(tree: Expr, locals: Locals): Value = tree match
    case Expr.UnitConst           => unit
    case Expr.BoolConst(value)    => Value(value.toString, Type.Bool)
    case Expr.Int32Const(value)   => Value(value.toString, Type.Int32)
    case Expr.IntConst(value)     => Value(value.toString, Type.Int64)
    case Expr.Float32Const(value) => decimal(value.toDouble, Type.Float32)
    case Expr.Float64Const(value) => decimal(value, Type.Float64)

    case Expr.Local(name) =>
      locals(name) match
        case Local.Fixed(value)          => value
        case Local.Mutable(address, tpe) => register(tpe, s"load ${typeName(tpe)}, ptr $address")

    case Expr.Global(name, _) if ownGlobals.contains(name) => ownGlobal(ownGlobals(name))
    case Expr.Global(name, tpe) => register(tpe, s"load ${typeName(tpe)}, ptr ${Emitter.global(name)}")

    case Expr.Let(name, value, body) =>
      expr(body, locals.updated(name, Local.Fixed(expr(value, locals))))

    case Expr.LetMutable(name, value, body) =>
      val initial = expr(value, locals)
      val address = s"%m${freshId()}"
      reservations ++= s"  $address = alloca ${typeName(initial.tpe)}\n"
      line(s"store ${initial.typed}, ptr $address")
      expr(body, locals.updated(name, Local.Mutable(address, initial.tpe)))

    case Expr.Assign(name, value) =>
      val assigned = expr(value, locals)
      locals(name) match
        case Local.Mutable(address, _) => line(s"store ${assigned.typed}, ptr $address")
        case Local.Fixed(_)            => throw IllegalArgumentException(s"local '$name' can't be assigned to")
      unit

    case Expr.Then(first, second) =>
      expr(first, locals): Unit
      expr(second, locals)

    // The processor can't guess these wrong, unlike a jump.
    case Expr.If(condition, thenBranch, elseBranch) if isCheap(thenBranch, locals) && isCheap(elseBranch, locals) =>
      val chosen = expr(condition, locals)
      val thenValue = expr(thenBranch, locals)
      val elseValue = expr(elseBranch, locals)
      register(thenValue.tpe, s"select ${chosen.typed}, ${thenValue.typed}, ${elseValue.typed}")

    case Expr.If(condition, Expr.Assign(name, value), Expr.UnitConst) if isCheap(value, locals) =>
      expr(Expr.Assign(name, Expr.If(condition, value, Expr.Local(name))), locals)

    case Expr.If(condition, thenBranch, elseBranch) =>
      val id = freshId()
      val conditionValue = expr(condition, locals)
      line(s"br ${conditionValue.typed}, label %then$id, label %else$id")

      startBlock(s"then$id")
      val thenValue = expr(thenBranch, locals)
      val thenEnd = currentBlock // a nested If moves on to another block
      line(s"br label %end$id")

      startBlock(s"else$id")
      val elseValue = expr(elseBranch, locals)
      val elseEnd = currentBlock
      line(s"br label %end$id")

      startBlock(s"end$id")
      register(
        thenValue.tpe,
        s"phi ${typeName(thenValue.tpe)} [ ${thenValue.text}, %$thenEnd ], [ ${elseValue.text}, %$elseEnd ]"
      )

    case loop @ Expr.While(condition, body) =>
      val id = freshId()
      line(s"br label %test$id")
      startBlock(s"test$id")
      val conditionValue = expr(condition, locals)
      line(s"br ${conditionValue.typed}, label %body$id, label %end$id")
      startBlock(s"body$id")
      expr(body, locals): Unit
      val mark = places.flatMap(places => loop.place.map(places.of)).getOrElse("")
      line(s"br label %test$id$mark")
      startBlock(s"end$id")
      unit

    case Expr.Binary(op, left, right) =>
      val leftValue = expr(left, locals)
      val rightValue = expr(right, locals)
      binary(op, leftValue, rightValue)

    case Expr.Checked(op, left, right, message) =>
      val leftValue = expr(left, locals)
      val rightValue = expr(right, locals)
      val tpe = typeName(leftValue.tpe)
      val name = op match
        case CheckedOp.Add => "sadd"
        case CheckedOp.Sub => "ssub"
        case CheckedOp.Mul => "smul"
        case CheckedOp.UnsignedAdd => "uadd"
        case CheckedOp.UnsignedSub => "usub"
        case CheckedOp.UnsignedMul => "umul"
      val id = freshId()
      line(s"%pair$id = call {$tpe, i1} @llvm.$name.with.overflow.$tpe(${leftValue.typed}, ${rightValue.typed})")
      line(s"%failed$id = extractvalue {$tpe, i1} %pair$id, 1")
      line(s"br i1 %failed$id, label %stop$id, label %go$id")
      startBlock(s"stop$id")
      stop(message)
      startBlock(s"go$id")
      register(leftValue.tpe, s"extractvalue {$tpe, i1} %pair$id, 0")

    case Expr.Convert(value, to, isUnsigned) => convert(expr(value, locals), to, isUnsigned)

    // Only several threads could mix their lines.
    case Expr.Call("jez_begin_line" | "jez_end_line", _) if threads.isOne => unit
    case Expr.Call(name, args) if externals.contains(name) =>
      val argValues = args.map(expr(_, locals)).map(v => if v.tpe == Type.Bool then s"i1 zeroext ${v.text}" else v.typed)
      externals(name).result match
        case Type.Unit =>
          line(s"call void @$name(${argValues.mkString(", ")})")
          unit
        case result =>
          val shown = if result == Type.Bool then "zeroext i1" else typeName(result)
          register(result, s"call $shown @$name(${argValues.mkString(", ")})")

    case Expr.Call(name, args) =>
      val argValues = args.map(expr(_, locals))
      val result = resultTypes(name)
      register(result, s"call ${typeName(result)} ${symbol(name)}(${argValues.map(_.typed).mkString(", ")})")

    case Expr.Make(name, caseIndex, fields) =>
      make(program.layout(name).get, caseIndex, fields.map(expr(_, locals)))

    case Expr.MakeIn(room, name, caseIndex, fields, isSame, unchanged) =>
      val layout = program.layout(name).get
      val values = fields.map(expr(_, locals))
      val memory = expr(Expr.Local(room), locals)
      val id = freshId()
      line(s"%none$id = icmp eq ptr ${memory.text}, null")
      line(s"br i1 %none$id, label %fresh$id, label %again$id")
      startBlock(s"fresh$id")
      val fresh = make(layout, caseIndex, values)
      val after = currentBlock
      line(s"br label %made$id")
      startBlock(s"again$id")
      // The count is still that of one reference.
      if !isSame then storeInBox(memory.text, layout, caseIndex, s"i32 ${layouts.number(layout, caseIndex)}", 1)
      for (value, index) <- values.zipWithIndex if !unchanged(index) do
        storeInBox(memory.text, layout, caseIndex, value.typed, layouts.boxPosition(layout, caseIndex, index))
      line(s"br label %made$id")
      startBlock(s"made$id")
      register(fresh.tpe, s"phi ptr [ ${fresh.text}, %$after ], [ ${memory.text}, %again$id ]")

    case Expr.Field(place, caseIndex, index) => field(expr(place, locals), caseIndex, index)
    case Expr.CaseOf(place)                  => caseOf(expr(place, locals))

    case Expr.Load(place, caseIndex, index) =>
      val data = expr(place, locals)
      loadField(data.text, layouts.layout(data.tpe), caseIndex, index)
    case Expr.Store(place, caseIndex, index, value) =>
      val stored = expr(value, locals)
      val data = expr(place, locals)
      line(s"store ${stored.typed}, ptr ${fieldAddress(data.text, layouts.layout(data.tpe), caseIndex, index)}, ${Emitter.fieldTag}")
      unit
    case Expr.TextConst(text) => Value(texts.constant(text), Type.Text)

    case Expr.WeakTo(place)    => weakTo(expr(place, locals))
    case Expr.WeakToNothing(layout) => Value("@jez_link_to_nothing", Type.Weak(layout))
    case Expr.Exists(place) =>
      val target = register(Type.Text, s"load ptr, ptr ${linkTarget(expr(place, locals).text)}")
      register(Type.Bool, s"icmp ne ptr ${target.text}, null")
    case Expr.Strong(place) =>
      val link = expr(place, locals)
      val Type.Weak(layout) = link.tpe: @unchecked
      register(Type.Data(layout), s"load ptr, ptr ${linkTarget(link.text)}")

    case Expr.NewArray(element, capacity, isFull) =>
      val room = expr(capacity, locals)
      val size = convert(room, Type.Int64)
      val array = register(
        Type.Array(element),
        s"call ptr @jez_new_array(${size.typed}, i64 ${layouts.sizeOf(element)._1}, i32 ${layouts.arrayNumber(element)}, i32 ${if isFull then room.text else "0"})"
      )
      array

    case Expr.Append(name, value) =>
      val added = expr(value, locals)
      locals(name) match
        case Local.Mutable(address, Type.Array(element)) => append(address, element, added)
        case _ => throw IllegalArgumentException(s"local '$name' is not a mutable array")

    case Expr.AppendTo(place, caseIndex, index, value) =>
      val added = expr(value, locals)
      val data = expr(place, locals)
      append(fieldAddress(data.text, layouts.layout(data.tpe), caseIndex, index), added.tpe, added)

    case Expr.Resize(place, length) =>
      val size = expr(length, locals)
      line(s"store ${size.typed}, ptr ${headerAddress(expr(place, locals), 2)}, ${Emitter.lengthTag}")
      unit

    case Expr.IsOnly(place) =>
      val references = countOf(expr(place, locals).text)
      register(Type.Bool, s"icmp eq ${references.typed}, 1")

    case Expr.AddressOf(place) => register(Type.Int64, s"ptrtoint ptr ${expr(place, locals).text} to i64")
    case Expr.Return(_, _) => throw IllegalArgumentException("a function must end at its end")
    case Expr.Take(_, _) | Expr.Put(_, _, _) => throw IllegalArgumentException("references are not counted yet")

    case Expr.MatchingBytes(place, index, byte) =>
      val array = expr(place, locals)
      val at = expr(index, locals)
      val wanted = register(Type.Int32, s"and ${expr(byte, locals).typed}, 255")
      val id = freshId()
      line(s"%bytes$id = load <16 x i8>, ptr ${elementAddress(array, Type.Int64, at)}, align 8, ${elementTag(Type.Int64)}")
      line(s"%byte$id = trunc ${wanted.typed} to i8")
      line(s"%one$id = insertelement <16 x i8> poison, i8 %byte$id, i64 0")
      line(s"%all$id = shufflevector <16 x i8> %one$id, <16 x i8> poison, <16 x i32> zeroinitializer")
      line(s"%equal$id = icmp eq <16 x i8> %bytes$id, %all$id")
      line(s"%bits$id = bitcast <16 x i1> %equal$id to i16")
      register(Type.Int32, s"zext i16 %bits$id to i32")

    case Expr.Bits(value)          => register(Type.Int64, s"bitcast ${expr(value, locals).typed} to i64")
    case Expr.TrailingZeros(value) => register(Type.Int32, s"call i32 @llvm.cttz.i32(${expr(value, locals).typed}, i1 true)")

    case Expr.Element(place, index) =>
      val array = expr(place, locals)
      val Type.Array(element) = array.tpe: @unchecked
      loadElement(array, element, expr(index, locals))

    case Expr.SetElement(place, index, value) =>
      val at = expr(index, locals)
      val stored = expr(value, locals)
      val array = expr(place, locals)
      line(s"store ${stored.typed}, ptr ${elementAddress(array, stored.tpe, at)}, align ${layouts.sizeOf(stored.tpe)._2}, ${elementTag(stored.tpe)}")
      unit

    case Expr.Length(place) =>
      val data = expr(place, locals)
      header(data, if data.tpe == Type.Text then 3 else 2, Emitter.lengthTag)
    case Expr.ByteLength(place) => header(expr(place, locals), 2, Emitter.lengthTag)
    case Expr.ByteAt(place, index) =>
      val text = expr(place, locals)
      val at = convert(expr(index, locals), Type.Int64)
      val address = s"%r${freshId()}"
      line(s"$address = getelementptr inbounds i8, ptr ${register(text.tpe, s"getelementptr inbounds i8, ${text.typed}, i64 ${Emitter.headerSize}").text}, ${at.typed}")
      val byte = s"%r${freshId()}"
      line(s"$byte = load i8, ptr $address, ${elementTag(Type.Bool)}")
      register(Type.Int32, s"zext i8 $byte to i32")

    case Expr.Same(left, right) =>
      val first = expr(left, locals)
      val second = expr(right, locals)
      register(Type.Bool, s"icmp eq ${first.typed}, ${second.text}")

    case Expr.Keep(value) =>
      val kept = expr(value, locals)
      eachReference(kept)(reference => line(s"call void @jez_keep(ptr $reference)"))
      kept

    case Expr.Drop(value) =>
      eachReference(expr(value, locals))(reference => line(s"call void @jez_drop(ptr $reference)"))
      unit

    case Expr.Open(name, caseIndex, names, body, room) =>
      val (values, memory) = open(expr(Expr.Local(name), locals), caseIndex, names.map(_._2), room.isDefined)
      expr(body, locals ++ names.map(_._1).zip(values.map(Local.Fixed(_))) ++ room.map(_ -> Local.Fixed(memory)))
    case Expr.FreeRoom(name, size) =>
      val id = freshId()
      val memory = expr(Expr.Local(name), locals)
      line(s"%unused$id = icmp eq ptr ${memory.text}, null")
      line(s"br i1 %unused$id, label %given$id, label %give$id")
      startBlock(s"give$id")
      release(memory.text, size)
      line(s"br label %given$id")
      startBlock(s"given$id")
      unit

    case Expr.Write(value, isUnsigned) =>
      val written = expr(value, locals)
      written.tpe match
        case Type.Bool              => line(s"call void @jez_write_bool(i1 zeroext ${written.text})")
        case whole if whole.isWhole =>
          line(s"call void @jez_write_${if isUnsigned then "uint64" else "int64"}(${convert(written, Type.Int64, isUnsigned).typed})")
        case Type.Float16           => line(s"call void @jez_write_float16(${convert(written, Type.Float32).typed})")
        case Type.Float32           => line(s"call void @jez_write_float32(${written.typed})")
        case Type.Float64           => line(s"call void @jez_write_float64(${written.typed})")
        case other                  => throw IllegalArgumentException(s"$other can't be written")
      unit

    case Expr.WriteText(text) =>
      line(s"call void @jez_write_text(${texts.arguments(text)})")
      unit

    case Expr.Share(place) =>
      if !threads.isOne then eachReference(expr(place, locals))(reference => line(s"call void @jez_share(ptr $reference)"))
      unit
    case Expr.WriteIdentity(place) =>
      line(s"call void @jez_write_identity(${expr(place, locals).typed})")
      unit

    case Expr.StopAtIndex(message, index, size) =>
      val at = expr(index, locals)
      val limit = expr(size, locals)
      line(s"call void @jez_stop_at_index(${texts.arguments(message)}, ${at.typed}, ${limit.typed})")
      line("unreachable")
      startBlock(s"after${freshId()}")
      unit

    case Expr.Stop(message) =>
      stop(message)
      startBlock(s"after${freshId()}") // never reached, but the code that follows needs a block
      unit

  /** Adds a value to the array that the variable or field at `address` refers to. */
  private def append(address: String, element: Type, added: Value): Value =
    val id = freshId()
    val before = currentBlock
    val array = register(Type.Array(element), s"load ptr, ptr $address")
    val length = header(array, 2, Emitter.lengthTag)
    val capacity = header(array, 3, Emitter.lengthTag)
    val isFull = register(Type.Bool, s"icmp eq ${length.typed}, ${capacity.text}")
    line(s"br ${isFull.typed}, label %grow$id, label %append$id")
    startBlock(s"grow$id")
    val grown = register(array.tpe, s"call ptr @jez_grow_array(${array.typed}, i64 ${layouts.sizeOf(element)._1})")
    line(s"store ${grown.typed}, ptr $address")
    line(s"br label %append$id")
    startBlock(s"append$id")
    val target = register(array.tpe, s"phi ptr [ ${array.text}, %$before ], [ ${grown.text}, %grow$id ]")
    line(s"store ${added.typed}, ptr ${elementAddress(target, element, length)}, align ${layouts.sizeOf(element)._2}, ${elementTag(element)}")
    val more = register(Type.Int32, s"add ${length.typed}, 1")
    line(s"store ${more.typed}, ptr ${headerAddress(target, 2)}, ${Emitter.lengthTag}")
    unit

  private def headerAddress(data: Value, position: Int): String =
    register(data.tpe, s"getelementptr inbounds i32, ${data.typed}, i64 $position").text

  private def header(data: Value, position: Int, tag: String): Value =
    val address = headerAddress(data, position)
    val name = s"%r${freshId()}"
    // The range lets LLVM turn the two halves of a bounds check into one.
    line(s"$name = load i32, ptr $address, $tag, !range !5")
    Value(name, Type.Int32)

  private def elementAddress(array: Value, element: Type, index: Value): String =
    val start = register(array.tpe, s"getelementptr inbounds i8, ${array.typed}, i64 ${Emitter.headerSize}")
    register(array.tpe, s"getelementptr inbounds ${typeName(element)}, ${start.typed}, ${convert(index, Type.Int64).typed}").text

  private def elementTag(element: Type): String = Emitter.elementTag(typeName(element) == "ptr", element)

  private def loadElement(array: Value, element: Type, index: Value): Value =
    register(element, s"load ${typeName(element)}, ptr ${elementAddress(array, element, index)}, align ${layouts.sizeOf(element)._2}, ${elementTag(element)}")

  private def make(layout: Layout, caseIndex: Int, fields: List[Value]): Value =
    val tpe = Type.Data(layout.name)
    if layout.boxed then
      if fields.isEmpty then Value(layouts.plainAddress(caseIndex), tpe)
      else
        val data = Value(allocate(layouts.boxSize(layout, caseIndex)), tpe)
        def store(value: String, position: Int): Unit = storeInBox(data.text, layout, caseIndex, value, position)
        store(s"i32 ${threads.oneReference}", 0)
        store(s"i32 ${layouts.number(layout, caseIndex)}", 1)
        for (value, index) <- fields.zipWithIndex do store(value.typed, layouts.boxPosition(layout, caseIndex, index))
        if layout.isObserved then store("ptr null", layouts.boxPosition(layout, caseIndex, fields.length))
        data
    else
      val shape = layouts.inPlace(layout)
      val blank = Value(layouts.blank(tpe), tpe)
      val start = shape.choice match
        case layouts.Choice.One          => blank
        case layouts.Choice.Index(index) =>
          register(tpe, s"insertvalue ${blank.typed}, ${typeName(index)} ${layouts.wholeConstant(caseIndex, index)}, ${layouts.indexPosition(shape)}")
        case layouts.Choice.ByValue(full, _) if caseIndex == full => blank
        case layouts.Choice.ByValue(full, spare) =>
          val number = if caseIndex < full then caseIndex else caseIndex - 1
          register(tpe, s"insertvalue ${blank.typed}, ${spare.tpe} ${spare.value(number)}, ${spare.path.mkString(", ")}")
      fields.zip(shape.slotOf(caseIndex)).foldLeft(start) { case (data, (value, slot)) =>
        // A box in this slot can have another type, but not another LLVM type.
        register(tpe, s"insertvalue ${data.typed}, ${value.typed}, ${shape.positionOf(slot)}")
      }

  private def storeInBox(address: String, layout: Layout, caseIndex: Int, value: String, position: Int): Unit =
    val place = register(Type.Data(layout.name), s"getelementptr inbounds ${layouts.boxName(layout, caseIndex)}, ptr $address, i32 0, i32 $position")
    line(s"store $value, ptr ${place.text}")

  /** Data of the same size class can take over the memory. */
  private def allocate(size: Int): String =
    val address = s"%r${freshId()}"
    line(s"$address = " + (if isSmall(size) then s"call ptr @jez_new(i64 ${sizeClass(size)})" else s"call ptr @jez_allocate(i64 ${sizeClass(size) * 16})"))
    address

  /** Where the address of the link is in observed data. */
  private def linkAddress(data: String, layout: Layout, caseIndex: Int): String =
    fieldAddress(data, layout, caseIndex, layout.cases(caseIndex).length)

  private def linkTarget(link: String): String =
    val address = s"%r${freshId()}"
    line(s"$address = getelementptr inbounds %jez_link, ptr $link, i32 0, i32 2")
    address

  /** Returns a new reference to the link of an object, which gets one if it has none. */
  private def weakTo(data: Value): Value =
    val layout = layouts.layout(data.tpe)
    val tpe = Type.Weak(layout.name)
    val id = freshId()
    val place = linkAddress(data.text, layout, 0)
    val found = register(tpe, s"load ptr, ptr $place")
    val before = currentBlock
    line(s"%unlinked$id = icmp eq ptr ${found.text}, null")
    line(s"br i1 %unlinked$id, label %link$id, label %linked$id")
    startBlock(s"link$id")
    val made = allocate(linkSize)
    line(s"store i32 ${threads.oneReference}, ptr $made")
    line(s"store i32 ${layouts.linkNumber}, ptr ${register(tpe, s"getelementptr inbounds %jez_link, ptr $made, i32 0, i32 1").text}")
    line(s"store ptr ${data.text}, ptr ${linkTarget(made)}")
    line(s"store ptr $made, ptr $place")
    line(s"br label %linked$id")
    startBlock(s"linked$id")
    val link = register(tpe, s"phi ptr [ ${found.text}, %$before ], [ $made, %link$id ]")
    line(s"call void @jez_keep(ptr ${link.text})")
    link

  /** Calls the `ending` of an object that is about to be freed, while it still holds its fields. */
  private def end(data: String, layout: Layout, caseIndex: Int): Unit =
    for name <- layout.ending do line(s"call void @$name(${loadField(data, layout, caseIndex, 0).typed})")

  /** Tells the weak references to an object that it is freed. `giveUp` is the function that drops the link. */
  private def unlink(data: String, layout: Layout, caseIndex: Int, giveUp: String): Unit =
    if layout.isObserved then
      val id = freshId()
      val link = register(Type.Text, s"load ptr, ptr ${linkAddress(data, layout, caseIndex)}").text
      line(s"%unlinked$id = icmp eq ptr $link, null")
      line(s"br i1 %unlinked$id, label %freed$id, label %unlink$id")
      startBlock(s"unlink$id")
      line(s"store ptr null, ptr ${linkTarget(link)}")
      line(s"call void $giveUp(ptr $link)")
      line(s"br label %freed$id")
      startBlock(s"freed$id")

  private val linkSize = 16

  /** The reference count, which other threads can be changing. */
  private def countOf(data: String): Value =
    register(Type.Int32, if threads.isOne then s"load i32, ptr $data" else s"load atomic i32, ptr $data monotonic, align 4")

  private def isSmall(size: Int): Boolean = !checkMemory && sizeClass(size) <= Emitter.largestClass

  private def sizeClass(size: Int): Int = (size + 15) / 16

  /** Gives back the memory of an object, but not what it refers to. */
  private def release(address: String, size: Int): Unit =
    if isSmall(size) then line(s"call void @jez_recycle(ptr $address, i64 ${sizeClass(size)})")
    else line(s"call void @jez_release(ptr $address)")

  /** Returns the fields with the given indexes, which now belong to the caller, and gives up `data`.
    * With `keepsRoom`, the memory also goes to the caller if nothing else refers to the data. Otherwise, it is null.
    */
  private def open(data: Value, caseIndex: Int, indexes: List[Int], keepsRoom: Boolean): (List[Value], Value) =
    val layout = layouts.layout(data.tpe)
    val values = indexes.map(field(data, caseIndex, _))
    val unused = layout.cases(caseIndex).indices.filter(i => !indexes.contains(i) && program.isCounted(layout.cases(caseIndex)(i)))
    def dropUnused(): Unit =
      for index <- unused do
        eachReference(field(data, caseIndex, index))(reference => line(s"call void @jez_drop(ptr $reference)"))
    if !layout.boxed then
      dropUnused()
      (values, Value("null", data.tpe))
    else
      val id = freshId()
      val references = countOf(data.text)
      val isOnly = register(Type.Bool, s"icmp eq ${references.typed}, 1")
      line(s"br ${isOnly.typed}, label %only$id, label %shared$id")
      startBlock(s"only$id")
      end(data.text, layout, caseIndex)
      dropUnused()
      unlink(data.text, layout, caseIndex, "@jez_drop")
      if !keepsRoom then release(data.text, layouts.boxSize(layout, caseIndex))
      val only = currentBlock
      line(s"br label %opened$id")
      startBlock(s"shared$id")
      for value <- values do eachReference(value)(reference => line(s"call void @jez_keep(ptr $reference)"))
      if threads.isOne then
        val fewer = register(Type.Int32, s"sub ${references.typed}, 1")
        line(s"store ${fewer.typed}, ptr ${data.text}")
      else line(s"call void @jez_drop(ptr ${data.text})")
      val shared = currentBlock
      line(s"br label %opened$id")
      startBlock(s"opened$id")
      val memory = if keepsRoom then register(data.tpe, s"phi ptr [ ${data.text}, %$only ], [ null, %$shared ]") else Value("null", data.tpe)
      (values, memory)

  private def field(data: Value, caseIndex: Int, index: Int): Value =
    val layout = layouts.layout(data.tpe)
    val tpe = layout.cases(caseIndex)(index)
    if layout.boxed then loadField(data.text, layout, caseIndex, index)
    else
      val shape = layouts.inPlace(layout)
      register(tpe, s"extractvalue ${data.typed}, ${shape.positionOf(shape.slotOf(caseIndex)(index))}")

  private def loadField(address: String, layout: Layout, caseIndex: Int, index: Int): Value =
    val tpe = layout.cases(caseIndex)(index)
    register(tpe, s"load ${typeName(tpe)}, ptr ${fieldAddress(address, layout, caseIndex, index)}, ${Emitter.fieldTag}")

  private def fieldAddress(address: String, layout: Layout, caseIndex: Int, index: Int): String =
    val position = s"%r${freshId()}"
    line(s"$position = getelementptr inbounds ${layouts.boxName(layout, caseIndex)}, ptr $address, i32 0, i32 ${layouts.boxPosition(layout, caseIndex, index)}")
    position

  private def caseOf(data: Value): Value =
    val layout = layouts.layout(data.tpe)
    if layout.cases.length == 1 then Value("0", Type.Int32)
    else if !layout.boxed then caseInPlace(data, layout)
    else
      def loaded: Value =
        val position = s"%r${freshId()}"
        line(s"$position = getelementptr inbounds { i32, i32 }, ptr ${data.text}, i32 0, i32 1")
        val number = register(Type.Int32, s"load i32, ptr $position")
        register(Type.Int32, s"sub ${number.typed}, ${layouts.number(layout, 0)}")
      if layout.cases.forall(_.nonEmpty) then loaded
      else
        val id = freshId()
        val address = register(Type.Int64, s"ptrtoint ptr ${data.text} to i64")
        val isPlain = register(Type.Bool, s"trunc ${address.typed} to i1")
        line(s"br ${isPlain.typed}, label %plain$id, label %boxed$id")
        startBlock(s"plain$id")
        val half = register(Type.Int64, s"lshr ${address.typed}, 1")
        val plainIndex = register(Type.Int32, s"trunc ${half.typed} to i32")
        line(s"br label %known$id")
        startBlock(s"boxed$id")
        val boxedIndex = loaded
        line(s"br label %known$id")
        startBlock(s"known$id")
        register(Type.Int32, s"phi i32 [ ${plainIndex.text}, %plain$id ], [ ${boxedIndex.text}, %boxed$id ]")

  private def caseInPlace(data: Value, layout: Layout): Value =
    val shape = layouts.inPlace(layout)
    shape.choice match
      case layouts.Choice.One => Value("0", Type.Int32)
      case layouts.Choice.Index(tpe) =>
        val index = register(tpe, s"extractvalue ${data.typed}, ${layouts.indexPosition(shape)}")
        if tpe == Type.Int32 then index else register(Type.Int32, s"zext ${index.typed} to i32")
      case layouts.Choice.ByValue(full, spare) =>
        val found = s"%r${freshId()}"
        line(s"$found = extractvalue ${data.typed}, ${spare.path.mkString(", ")}")
        val others = layout.cases.length - 1
        if others == 1 then
          val isOther = register(Type.Bool, s"icmp eq ${spare.tpe} $found, ${spare.value(0)}")
          register(Type.Int32, s"select ${isOther.typed}, i32 ${1 - full}, i32 $full")
        else
          // Addresses of data are much larger than those that stand for cases.
          val number = spare.whole match
            case None =>
              val address = register(Type.Int64, s"ptrtoint ptr $found to i64")
              register(Type.Int64, s"lshr ${address.typed}, 1")
            case Some(tpe) => register(Type.Int64, s"zext ${typeName(tpe)} $found to i64")
          val wide = register(Type.Int64, s"sub ${number.typed}, ${spare.used}")
          val isOther = register(Type.Bool, s"icmp ult ${wide.typed}, $others")
          val other = register(Type.Int32, s"trunc ${wide.typed} to i32")
          val isAfter = register(Type.Bool, s"icmp sge ${other.typed}, $full")
          val index = register(Type.Int32, s"add ${other.typed}, ${register(Type.Int32, s"zext ${isAfter.typed} to i32").text}")
          register(Type.Int32, s"select ${isOther.typed}, ${index.typed}, i32 $full")

  /** Calls `use` with each boxed reference that a value holds. */
  private def eachReference(value: Value)(use: String => Unit): Unit =
    if value.tpe == Type.Text || value.tpe.isInstanceOf[Type.Array | Type.Weak] then use(value.text)
    else if program.isCounted(value.tpe) then
      val layout = layouts.layout(value.tpe)
      if layout.boxed then use(value.text)
      else
        val shape = layouts.inPlace(layout)
        for (slot, index) <- shape.slots.zipWithIndex if program.isCounted(slot) do
          eachReference(register(slot, s"extractvalue ${value.typed}, ${shape.positionOf(index)}"))(use)

  /** Gives back the memory of an object in `jez_free`. Data that several threads used goes to all of them. */
  private def releaseDead(size: Int): Unit =
    if !isSmall(size) then line("call void @jez_release(ptr %data)")
    else if threads.isOne then line(s"call void @jez_recycle(ptr %data, i64 ${sizeClass(size)})")
    else
      val id = freshId()
      line(s"br i1 %was_shared, label %return$id, label %recycle$id")
      startBlock(s"return$id")
      line(s"call void @jez_return(ptr %data, i64 ${sizeClass(size)})")
      line("br label %next")
      startBlock(s"recycle$id")
      line(s"call void @jez_recycle(ptr %data, i64 ${sizeClass(size)})")

  /** Goes over the elements of the array in `%data`. The labels start with the array's number. */
  private def eachElement(element: Type, number: Int)(use: String => Unit): Unit =
    val array = Value("%data", Type.Array(element))
    val length = header(array, 2, Emitter.lengthTag)
    line(s"br label %test$number")
    startBlock(s"test$number")
    line(s"%index$number = phi i32 [ 0, %case$number ], [ %following$number, %element$number.end ]")
    val index = Value(s"%index$number", Type.Int32)
    val isInside = register(Type.Bool, s"icmp slt ${index.typed}, ${length.text}")
    line(s"br ${isInside.typed}, label %element$number, label %finished$number")
    startBlock(s"element$number")
    eachReference(loadElement(array, element, index))(use)
    line(s"br label %element$number.end")
    startBlock(s"element$number.end")
    line(s"%following$number = add i32 ${index.text}, 1")
    line(s"br label %test$number")
    startBlock(s"finished$number")

  /** The boxed cases with fields: the layout, the index and the number of each. */
  private def boxedCases: List[(Layout, Int, Int)] =
    for
      layout <- program.layouts if layout.boxed
      (fields, index) <- layout.cases.zipWithIndex if fields.nonEmpty
    yield (layout, index, layouts.number(layout, index))

  /** `jez_share`, which marks an object and everything that it refers to, so
    * that other threads can use them. What is already marked ends the search.
    * The objects whose references still have to be marked wait where `jez_free`
    * keeps dead ones, which is empty at this time.
    */
  def sharing: String =
    val withReferences = boxedCases.filter((layout, index, _) => !layout.isGuarded && layout.cases(index).exists(program.isCounted))
    val arrays = program.arrays.filter(program.isCounted)
    for (layout, caseIndex, number) <- withReferences do
      startBlock(s"case$number")
      for (tpe, index) <- layout.cases(caseIndex).zipWithIndex if program.isCounted(tpe) do
        eachReference(loadField("%data", layout, caseIndex, index))(reference => line(s"call void @jez_mark(ptr $reference)"))
      line("br label %next")
    for element <- arrays do
      val number = layouts.arrayNumber(element)
      startBlock(s"case$number")
      eachElement(element, number)(reference => line(s"call void @jez_mark(ptr $reference)"))
      line("br label %next")
    val numbers = withReferences.map(_._3) ++ arrays.map(layouts.arrayNumber)
    s"""define internal void @jez_share(ptr %first) noinline {
       |entry:
       |${Emitter.ownData(threads)}
       |  %top_place = ${Emitter.ownField(threads, Emitter.deadTop)}
       |  %start_place = ${Emitter.ownField(threads, Emitter.deadStart)}
       |  call void @jez_mark(ptr %first)
       |  br label %next
       |loop:
       |  %position = getelementptr inbounds { i32, i32 }, ptr %data, i32 0, i32 1
       |  %number = load i32, ptr %position
       |  switch i32 %number, label %next [ ${numbers.map(number => s"i32 $number, label %case$number").mkString(" ")} ]
       |${out}next:
       |  %top = load ptr, ptr %top_place
       |  %start = load ptr, ptr %start_place
       |  %is_last = icmp eq ptr %top, %start
       |  br i1 %is_last, label %done, label %pop
       |pop:
       |  %place = getelementptr inbounds ptr, ptr %top, i64 -1
       |  %data = load ptr, ptr %place
       |  store ptr %place, ptr %top_place
       |  br label %loop
       |done:
       |  ret void
       |}
       |""".stripMargin

  /** `jez_free`, which frees an object, and then all others that only it kept alive. After
    * a lot of them, the free memory gets sorted, so that new data doesn't end up all over it.
    * With a loop instead of the call at the end, clang would make programs up to 20% slower.
    */
  def freeing: String =
    val cases = boxedCases
    for (layout, caseIndex, number) <- cases do
      startBlock(s"case$number")
      end("%data", layout, caseIndex)
      for (tpe, index) <- layout.cases(caseIndex).zipWithIndex if program.isCounted(tpe) do
        eachReference(loadField("%data", layout, caseIndex, index))(reference => line(s"call void @jez_give_up(ptr $reference)"))
      unlink("%data", layout, caseIndex, "@jez_give_up")
      releaseDead(layouts.boxSize(layout, caseIndex))
      line("br label %next")
    for element <- program.arrays do
      val number = layouts.arrayNumber(element)
      startBlock(s"case$number")
      val array = Value("%data", Type.Array(element))
      if program.isCounted(element) then eachElement(element, number)(reference => line(s"call void @jez_give_up(ptr $reference)"))
      val capacity = convert(header(array, 3, Emitter.lengthTag), Type.Int64)
      val bytes = register(Type.Int64, s"mul ${capacity.typed}, ${layouts.sizeOf(element)._1}")
      val size = register(Type.Int64, s"add ${bytes.typed}, ${Emitter.headerSize}")
      line(s"call void @jez_release_sized(ptr %data, ${size.typed})")
      line("br label %next")
    startBlock("case0")
    val textSize = register(Type.Int64, s"add ${convert(header(Value("%data", Type.Text), 2, Emitter.lengthTag), Type.Int64).typed}, ${Emitter.headerSize}")
    line(s"call void @jez_release_sized(ptr %data, ${textSize.typed})")
    line("br label %next")
    startBlock(s"case${layouts.linkNumber}")
    releaseDead(linkSize)
    line("br label %next")
    val numbers = 0 :: cases.map(_._3) ++ program.arrays.map(layouts.arrayNumber) :+ layouts.linkNumber
    s"""define internal void @jez_free(ptr %first) noinline {
       |entry:
       |${Emitter.ownData(threads)}
       |  %top_place = ${Emitter.ownField(threads, Emitter.deadTop)}
       |  %start_place = ${Emitter.ownField(threads, Emitter.deadStart)}
       |  br label %loop
       |loop:
       |  %data = phi ptr [ %first, %entry ], [ %other, %pop ]
       |  %freed = phi i32 [ 0, %entry ], [ %more, %pop ]
       |  %position = getelementptr inbounds { i32, i32 }, ptr %data, i32 0, i32 1
       |  %number = load i32, ptr %position
       |${if threads.isOne then "" else "  %references = load i32, ptr %data\n  %was_shared = icmp slt i32 %references, 0"}
       |  switch i32 %number, label %impossible [ ${numbers.map(number => s"i32 $number, label %case$number").mkString(" ")} ]
       |impossible:
       |  unreachable
       |${out}next:
       |  %top = load ptr, ptr %top_place
       |  %start = load ptr, ptr %start_place
       |  %is_last = icmp eq ptr %top, %start
       |  br i1 %is_last, label %done, label %pop
       |pop:
       |  %place = getelementptr inbounds ptr, ptr %top, i64 -1
       |  %other = load ptr, ptr %place
       |  store ptr %place, ptr %top_place
       |  %more = add i32 %freed, 1
       |  %is_many = icmp eq i32 %more, 32768
       |  br i1 %is_many, label %aside, label %loop, !prof !20
       |aside:
       |  call void @jez_set_all_aside()
       |  notail call void @jez_free(ptr %other)
       |  ret void
       |done:
       |  ret void
       |}
       |""".stripMargin

  private def stop(message: String): Unit =
    line(s"call void @jez_stop(${texts.arguments(message)})")
    line("unreachable")

  /** LLVM reads a decimal number exactly only as the bits of a `double`, for `float` too. */
  private def decimal(value: Double, tpe: Type): Value =
    Value(f"0x${java.lang.Double.doubleToRawLongBits(value)}%016X", tpe)

  /** Whether it takes no longer to calculate a number or a condition than to find out whether it is needed. */
  private def isCheap(expr: Expr, locals: Map[String, Local], operations: Int = 2): Boolean = expr match
    case _: (Expr.BoolConst | Expr.Int32Const | Expr.IntConst) => true
    case Expr.Global(_, tpe) => isNumber(tpe)
    case Expr.Local(name) =>
      locals(name) match
        case Local.Fixed(value)    => isNumber(value.tpe)
        case Local.Mutable(_, tpe) => isNumber(tpe)
    case Expr.Binary(op, left, right) =>
      operations > 0 && !Emitter.divisions(op) && isCheap(left, locals, operations - 1) && isCheap(right, locals, operations - 1)
    case _ => false

  private def isNumber(tpe: Type): Boolean = tpe == Type.Bool || tpe.isWhole

  private def binary(op: BinaryOp, left: Value, right: Value): Value =
    val tpe = left.tpe
    val size = typeName(tpe)
    def result(instruction: String, rightText: String = right.text): Value =
      register(if op.isComparison then Type.Bool else tpe, s"$instruction ${left.typed}, $rightText")
    def shift(instruction: String): Value =
      result(instruction, register(tpe, s"and ${right.typed}, ${if tpe == Type.Int32 then 31 else 63}").text)

    op match
      case BinaryOp.WrappingAdd => result("add")
      case BinaryOp.WrappingSub => result("sub")
      case BinaryOp.WrappingMul => result("mul")
      // LLVM leaves the smallest number divided by -1 undefined, so -1 takes another way.
      case BinaryOp.WrappingDiv =>
        val isMinusOne = register(Type.Bool, s"icmp eq ${right.typed}, -1")
        val divisor = register(tpe, s"select ${isMinusOne.typed}, $size 1, ${right.typed}")
        val quotient = result("sdiv", divisor.text)
        val negated = register(tpe, s"sub $size 0, ${left.text}")
        register(tpe, s"select ${isMinusOne.typed}, ${negated.typed}, ${quotient.typed}")
      case BinaryOp.Rem =>
        val isMinusOne = register(Type.Bool, s"icmp eq ${right.typed}, -1")
        val divisor = register(tpe, s"select ${isMinusOne.typed}, $size 1, ${right.typed}")
        result("srem", divisor.text)
      case BinaryOp.UnsignedDiv           => result("udiv")
      case BinaryOp.UnsignedRem           => result("urem")
      case BinaryOp.And                   => result("and")
      case BinaryOp.Or                    => result("or")
      case BinaryOp.Xor                   => result("xor")
      case BinaryOp.ShiftLeft             => shift("shl")
      case BinaryOp.SignedShiftRight      => shift("ashr")
      case BinaryOp.UnsignedShiftRight    => shift("lshr")
      case BinaryOp.DecimalAdd            => result("fadd")
      case BinaryOp.DecimalSub            => result("fsub")
      case BinaryOp.DecimalMul            => result("fmul")
      case BinaryOp.DecimalDiv            => result("fdiv")
      case BinaryOp.DecimalRem            => result("frem")
      case BinaryOp.Equal                 => result("icmp eq")
      case BinaryOp.NotEqual              => result("icmp ne")
      case BinaryOp.SignedLess            => result("icmp slt")
      case BinaryOp.SignedLessOrEqual     => result("icmp sle")
      case BinaryOp.SignedGreater         => result("icmp sgt")
      case BinaryOp.SignedGreaterOrEqual  => result("icmp sge")
      case BinaryOp.UnsignedLess          => result("icmp ult")
      case BinaryOp.DecimalEqual          => result("fcmp oeq")
      case BinaryOp.DecimalNotEqual       => result("fcmp une")
      case BinaryOp.DecimalLess           => result("fcmp olt")
      case BinaryOp.DecimalLessOrEqual    => result("fcmp ole")
      case BinaryOp.DecimalGreater        => result("fcmp ogt")
      case BinaryOp.DecimalGreaterOrEqual => result("fcmp oge")

  private def convert(from: Value, to: Type, isUnsigned: Boolean = false): Value =
    def by(instruction: String): Value = register(to, s"$instruction ${from.typed} to ${typeName(to)}")
    (from.tpe, to) match
      case (same, _) if same == to          => from
      case (whole, _) if whole.isWhole && to.isWhole => by(if layouts.sizeOf(whole)._1 < layouts.sizeOf(to)._1 then (if isUnsigned then "zext" else "sext") else "trunc")
      case (decimal, _) if decimal.isDecimal && to.isDecimal => by(if layouts.sizeOf(decimal)._1 < layouts.sizeOf(to)._1 then "fpext" else "fptrunc")
      case (whole, _) if whole.isWhole      => by(if isUnsigned then "uitofp" else "sitofp")
      case (decimal, _) =>
        val source = if decimal == Type.Float32 then "f32" else "f64"
        register(to, s"call ${typeName(to)} @llvm.${if isUnsigned then "fptoui" else "fptosi"}.sat.${typeName(to)}.$source(${from.typed})")

  private def register(tpe: Type, instruction: String): Value =
    val name = s"%r${freshId()}"
    line(s"$name = $instruction")
    Value(name, tpe)

  private def startBlock(label: String): Unit =
    out ++= s"$label:\n"
    currentBlock = label

  private def line(text: String): Unit = out ++= s"  $text\n"

  private def freshId(): Int =
    nextId += 1
    nextId
