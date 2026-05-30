# ЛР2: Tagless final

Вариант: библиотека.

## Запуск

```bash
sbt run
```

## Структура

```text
src/main/scala/
  Monads.scala         // свой Monad, Reader, Writer, State, IO
  Algebras.scala       // tagless-final интерфейсы
  Interpreters.scala   // реализации интерфейсов
  LibraryDomain.scala  // логика библиотеки через F[_]
  LibraryApp.scala     // консольный сценарий через F[_]
  Main.scala           // запуск с F = IO
```

## Что сделано

Основная логика библиотеки находится в `LibraryDomain.scala` и написана через абстрактный эффект `F[_]`:

- `isRestricted[F]`
- `dueDate[F]`
- `fine[F]`
- `canBorrow[F]`
- `nextDay[F]`
- `addCopies[F]`
- `borrowBook[F]`
- `returnBook[F]`

`borrowBook` и `returnBook` возвращают новое состояние библиотеки вместе с результатом операции:

```scala
F[(LibraryState, Writer[Log, Either[String, Receipt]])]
```

Так состояние не теряется после выполнения операции.

## Алгебры

В `Algebras.scala` описаны три интерфейса:

- `ConsoleAlg[F]` — ввод и вывод;
- `ConfigAlg[F]` — параметры библиотеки;
- `LibraryAlg[F]` — операции выдачи и возврата.

В `Interpreters.scala` эти интерфейсы получают реализации. В `Main.scala` выбирается конкретный эффект:

```scala
LibraryApp.run[IO]().unsafeRun()
```
