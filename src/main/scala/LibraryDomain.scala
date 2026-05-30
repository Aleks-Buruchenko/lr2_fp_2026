import Algebras.ConfigAlg
import Monad.syntax._

object LibraryDomain {
  type Log = Vector[String]

  final case class ReaderProfile(name: String, borrowedCount: Int)
  final case class BorrowRecord(reader: String, dueDay: Int)

  final case class LibraryConfig(
      maxBooksPerReader: Int,
      loanPeriodDays: Int,
      finePerDay: Int,
      restrictedBooks: Set[String]
  )

  final case class LibraryState(
      catalog: Map[String, Int],
      borrowed: Map[String, List[BorrowRecord]],
      currentDay: Int
  )

  final case class Receipt(lines: Vector[String]) {
    def render: String = lines.mkString("\n")
  }

  type OperationResult = Writer[Log, Either[String, Receipt]]
  type TransitionResult = (LibraryState, OperationResult)

  def isRestricted[F[_]](book: String)(implicit C: ConfigAlg[F]): F[Boolean] =
    C.isRestricted(book)

  def dueDate[F[_]](today: Int)(implicit C: ConfigAlg[F]): F[Int] =
    C.dueDate(today)

  def fine[F[_]](daysLate: Int)(implicit C: ConfigAlg[F]): F[Int] =
    C.fine(daysLate)

  def canBorrow[F[_]](reader: ReaderProfile, book: String)(implicit C: ConfigAlg[F]): F[Boolean] =
    C.canBorrow(reader, book)

  def nextDay[F[_]](state: LibraryState)(implicit M: Monad[F]): F[(LibraryState, Int)] =
    M.pure {
      val next = state.copy(currentDay = state.currentDay + 1)
      (next, next.currentDay)
    }

  def addCopies[F[_]](book: String, amount: Int, state: LibraryState)(implicit M: Monad[F]): F[(LibraryState, Int)] =
    M.pure {
      val current = state.catalog.getOrElse(book, 0)
      val updatedCount = current + amount
      val nextState = state.copy(catalog = state.catalog.updated(book, updatedCount))
      (nextState, updatedCount)
    }

  def advanceDays[F[_]](days: Int, state: LibraryState)(implicit M: Monad[F]): F[(LibraryState, Int)] =
    if (days <= 0) M.pure((state, state.currentDay))
    else {
      for {
        next <- nextDay[F](state)
        (nextState, _) = next
        result <- advanceDays[F](days - 1, nextState)
      } yield result
    }

  def borrowBook[F[_]](
      readerName: String,
      book: String,
      state: LibraryState
  )(implicit M: Monad[F], C: ConfigAlg[F]): F[TransitionResult] = {
    val borrowedCount = booksBorrowedBy(readerName, state)
    val profile = ReaderProfile(readerName, borrowedCount)
    val available = state.catalog.getOrElse(book, 0)

    if (available <= 0) {
      M.pure(rejectedBorrow(state, readerName, book, s"'$book' нет в наличии"))
    } else {
      for {
        allowed <- canBorrow[F](profile, book)
        restricted <- isRestricted[F](book)
        config <- C.askConfig
        result <-
          if (!allowed) {
            val reason =
              if (restricted) s"книга '$book' запрещена к выдаче"
              else s"достигнут лимит книг: ${config.maxBooksPerReader}"
            M.pure(rejectedBorrow(state, readerName, book, reason))
          } else {
            dueDate[F](state.currentDay).map { returnDay =>
              val record = BorrowRecord(readerName, returnDay)
              val nextCatalog = state.catalog.updated(book, available - 1)
              val nextBorrowed = state.borrowed.updated(book, record :: state.borrowed.getOrElse(book, Nil))
              val nextState = state.copy(catalog = nextCatalog, borrowed = nextBorrowed)
              val log = Vector(
                s"Выдача одобрена: '$book' для читателя $readerName.",
                s"Дата возврата: день $returnDay."
              )
              val receipt = Receipt(
                Vector(
                  s"Читатель: $readerName",
                  "Операция: borrow",
                  "Результат: успешно",
                  s"Книга: $book",
                  s"Вернуть до дня: $returnDay"
                )
              )
              val writer: OperationResult = Writer(log, Right(receipt))
              (nextState, writer)
            }
          }
      } yield result
    }
  }

  def returnBook[F[_]](
      readerName: String,
      book: String,
      extraDays: Int,
      state: LibraryState
  )(implicit M: Monad[F], C: ConfigAlg[F]): F[TransitionResult] =
    advanceDays[F](extraDays, state).flatMap { case (advancedState, _) =>
      val records = advancedState.borrowed.getOrElse(book, Nil)
      val (matching, remaining) = extractReaderRecord(readerName, records)

      matching match {
        case None =>
          val log = Vector(s"Возврат отклонен: у читателя $readerName нет книги '$book'.")
          val receipt = Receipt(
            Vector(
              s"Читатель: $readerName",
              "Операция: return",
              "Результат: отказ",
              s"Причина: '$book' не числится за читателем"
            )
          )
          val writer: OperationResult = Writer(log, Left(receipt.render))
          M.pure((advancedState, writer))

        case Some(record) =>
          val daysLate = advancedState.currentDay - record.dueDay
          fine[F](daysLate).map { fineAmount =>
            val overdueLine =
              if (daysLate > 0) s"Просрочка: $daysLate дн."
              else "Просрочка: нет"

            val log = Vector(
              s"Книга '$book' возвращена читателем $readerName в день ${advancedState.currentDay}.",
              overdueLine,
              s"Штраф: $fineAmount."
            )
            val nextCatalog = advancedState.catalog.updated(book, advancedState.catalog.getOrElse(book, 0) + 1)
            val nextBorrowed =
              if (remaining.isEmpty) advancedState.borrowed - book
              else advancedState.borrowed.updated(book, remaining)
            val nextState = advancedState.copy(catalog = nextCatalog, borrowed = nextBorrowed)
            val receipt = Receipt(
              Vector(
                s"Читатель: $readerName",
                "Операция: return",
                "Результат: успешно",
                s"Книга: $book",
                s"День возврата: ${advancedState.currentDay}",
                overdueLine,
                s"Штраф: $fineAmount"
              )
            )
            val writer: OperationResult = Writer(log, Right(receipt))
            (nextState, writer)
          }
      }
    }

  def initialConfig: LibraryConfig =
    LibraryConfig(
      maxBooksPerReader = 3,
      loanPeriodDays = 14,
      finePerDay = 5,
      restrictedBooks = Set("Rare Manuscript", "First Folio")
    )

  def initialState(readerName: String): LibraryState =
    LibraryState(
      catalog = Map(
        "The Hobbit" -> 0,
        "Dune" -> 3,
        "War and Peace" -> 1,
        "Rare Manuscript" -> 1
      ),
      borrowed = Map(
        "The Hobbit" -> List(BorrowRecord(readerName, dueDay = 14))
      ),
      currentDay = 14
    )

  private def rejectedBorrow(state: LibraryState, readerName: String, book: String, reason: String): TransitionResult = {
    val log = Vector(s"Выдача отклонена: $reason.")
    val receipt = Receipt(
      Vector(
        s"Читатель: $readerName",
        "Операция: borrow",
        "Результат: отказ",
        s"Причина: $reason"
      )
    )
    val writer: OperationResult = Writer(log, Left(receipt.render))
    (state, writer)
  }

  private def booksBorrowedBy(readerName: String, state: LibraryState): Int =
    state.borrowed.values.flatten.count(_.reader == readerName)

  private def extractReaderRecord(readerName: String, records: List[BorrowRecord]): (Option[BorrowRecord], List[BorrowRecord]) =
    records match {
      case Nil => (None, Nil)
      case head :: tail if head.reader == readerName => (Some(head), tail)
      case head :: tail =>
        val (found, rest) = extractReaderRecord(readerName, tail)
        (found, head :: rest)
    }
}
