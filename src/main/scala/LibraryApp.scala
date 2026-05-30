import Algebras._
import LibraryDomain._
import Monad.syntax._

object LibraryApp {
  def run[F[_]]()(implicit
      M: Monad[F],
      console: ConsoleAlg[F],
      library: LibraryAlg[F]
  ): F[Unit] =
    for {
      _ <- console.putStrLn("Библиотека: команды borrow или return")
      _ <- console.putStrLn("Для возврата в начальном состоянии у читателя уже есть книга 'The Hobbit'.")
      _ <- console.putStr("Имя читателя: ")
      readerName <- console.readLine
      state = initialState(readerName)
      _ <- console.putStr("Команда (borrow/return): ")
      command <- console.readLine.map(_.trim.toLowerCase)
      _ <- console.putStr("Название книги: ")
      book <- console.readLine
      transition <- runCommand(command, readerName, book, state)
      (newState, result) = transition
      _ <- console.putStrLn("")
      _ <- console.putStrLn("Чек:")
      _ <- result.value match {
        case Left(error) => console.putStrLn(error)
        case Right(receipt) => console.putStrLn(receipt.render)
      }
      _ <- console.putStrLn("")
      _ <- console.putStrLn("Лог:")
      _ <- console.putStrLn(result.log.mkString("\n"))
      _ <- console.putStrLn("")
      _ <- console.putStrLn("Состояние после операции:")
      _ <- console.putStrLn(stateLine(newState, book))
    } yield ()

  private def runCommand[F[_]](
      command: String,
      readerName: String,
      book: String,
      state: LibraryState
  )(implicit M: Monad[F], console: ConsoleAlg[F], library: LibraryAlg[F]): F[TransitionResult] =
    command match {
      case "borrow" =>
        library.borrowBook(readerName, book, state)

      case "return" =>
        for {
          _ <- console.putStr("Сколько дней прошло с текущего дня перед возвратом? ")
          daysText <- console.readLine
          extraDays = parseDays(daysText)
          result <- library.returnBook(readerName, book, extraDays, state)
        } yield result

      case other =>
        val message = s"Неизвестная команда: $other"
        val writer: OperationResult = Writer(Vector(message), Left(message))
        M.pure((state, writer))
    }

  private def parseDays(value: String): Int =
    value.trim.toIntOption.getOrElse(0).max(0)

  private def stateLine(state: LibraryState, book: String): String =
    s"День: ${state.currentDay}; экземпляров '$book' в каталоге: ${state.catalog.getOrElse(book, 0)}"
}
