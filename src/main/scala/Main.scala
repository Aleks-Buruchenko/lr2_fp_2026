import Algebras.{ConfigAlg, LibraryAlg}
import Interpreters.{configAlg, ioConsole, libraryAlg}
import LibraryDomain.initialConfig

object Main extends App {
  private val config = initialConfig

  implicit val ioMonadInstance: Monad[IO] = IO.ioMonad
  implicit val configInterpreter: ConfigAlg[IO] = configAlg(config)
  implicit val library: LibraryAlg[IO] = libraryAlg[IO]

  LibraryApp.run[IO]().unsafeRun()
}
