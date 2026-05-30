trait Monad[M[_]] {
  def pure[A](value: A): M[A]

  def flatMap[A, B](fa: M[A])(f: A => M[B]): M[B]

  def map[A, B](fa: M[A])(f: A => B): M[B] =
    flatMap(fa)(a => pure(f(a)))
}

object Monad {
  object syntax {
    implicit final class MonadOps[F[_], A](fa: F[A])(implicit M: Monad[F]) {
      def map[B](f: A => B): F[B] = M.map(fa)(f)

      def flatMap[B](f: A => F[B]): F[B] = M.flatMap(fa)(f)
    }
  }
}

final case class Reader[Env, A](run: Env => A) {
  def map[B](f: A => B): Reader[Env, B] =
    Reader(env => f(run(env)))

  def flatMap[B](f: A => Reader[Env, B]): Reader[Env, B] =
    Reader(env => f(run(env)).run(env))
}

object Reader {
  def ask[Env]: Reader[Env, Env] =
    Reader(identity)

  implicit def readerMonad[Env]: Monad[({ type F[A] = Reader[Env, A] })#F] =
    new Monad[({ type F[A] = Reader[Env, A] })#F] {
      override def pure[A](value: A): Reader[Env, A] =
        Reader(_ => value)

      override def flatMap[A, B](fa: Reader[Env, A])(f: A => Reader[Env, B]): Reader[Env, B] =
        fa.flatMap(f)
    }
}

final case class Writer[Log, A](log: Log, value: A) {
  def map[B](f: A => B): Writer[Log, B] =
    Writer(log, f(value))

  def flatMap[B](f: A => Writer[Log, B])(implicit logMonoid: Monoid[Log]): Writer[Log, B] = {
    val next = f(value)
    Writer(logMonoid.combine(log, next.log), next.value)
  }
}

object Writer {
  def tell[Log](log: Log): Writer[Log, Unit] =
    Writer(log, ())

  implicit def writerMonad[Log](implicit logMonoid: Monoid[Log]): Monad[({ type F[A] = Writer[Log, A] })#F] =
    new Monad[({ type F[A] = Writer[Log, A] })#F] {
      override def pure[A](value: A): Writer[Log, A] =
        Writer(logMonoid.empty, value)

      override def flatMap[A, B](fa: Writer[Log, A])(f: A => Writer[Log, B]): Writer[Log, B] =
        fa.flatMap(f)
    }
}

final case class State[S, A](run: S => (S, A)) {
  def map[B](f: A => B): State[S, B] =
    State { state =>
      val (nextState, value) = run(state)
      (nextState, f(value))
    }

  def flatMap[B](f: A => State[S, B]): State[S, B] =
    State { state =>
      val (nextState, value) = run(state)
      f(value).run(nextState)
    }
}

object State {
  def pure[S, A](value: A): State[S, A] =
    State(state => (state, value))

  def get[S]: State[S, S] =
    State(state => (state, state))

  def set[S](newState: S): State[S, Unit] =
    State(_ => (newState, ()))

  def modify[S](f: S => S): State[S, Unit] =
    State(state => {
      val next = f(state)
      (next, ())
    })

  implicit def stateMonad[S]: Monad[({ type F[A] = State[S, A] })#F] =
    new Monad[({ type F[A] = State[S, A] })#F] {
      override def pure[A](value: A): State[S, A] =
        State.pure(value)

      override def flatMap[A, B](fa: State[S, A])(f: A => State[S, B]): State[S, B] =
        fa.flatMap(f)
    }
}

final case class IO[A](unsafeRun: () => A) {
  def map[B](f: A => B): IO[B] =
    IO(() => f(unsafeRun()))

  def flatMap[B](f: A => IO[B]): IO[B] =
    IO(() => f(unsafeRun()).unsafeRun())
}

object IO {
  def pure[A](value: A): IO[A] =
    IO(() => value)

  def delay[A](thunk: => A): IO[A] =
    IO(() => thunk)

  implicit val ioMonad: Monad[IO] = new Monad[IO] {
    override def pure[A](value: A): IO[A] =
      IO.pure(value)

    override def flatMap[A, B](fa: IO[A])(f: A => IO[B]): IO[B] =
      fa.flatMap(f)
  }
}

trait Monoid[A] {
  def empty: A
  def combine(left: A, right: A): A
}

object Monoid {
  implicit val vectorStringMonoid: Monoid[Vector[String]] = new Monoid[Vector[String]] {
    override def empty: Vector[String] = Vector.empty

    override def combine(left: Vector[String], right: Vector[String]): Vector[String] =
      left ++ right
  }
}
