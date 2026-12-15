import java.nio.file.Paths
import java.time.Instant

class SourcesHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        for
          _ <- showSources(ctx, session.sources)
          _ <- showManagementMenu(ctx)
          action <- readAction(ctx, session)

          result <- action match
            case Left(err) =>
              ctx.ui.println(ParseErrorRender.render(err))
                .map(_ => state)

            case Right(SourceAction.Back) =>
              IO(state)

            case Right(action) =>
              performAction(ctx, session, action)
                .flatMap(handleActionResult(state, ctx, session, _))
        yield result

  private def formatMinute(i: Instant): String =
    i.toString.take(16).replace("T", " ")

  private def showSource( // для одного источника
                          ctx: AppContext,
                          source: Source,
                          idx: Int
                        ): IO[Unit] =
    val status =
      if source.enabled then "ВКЛЮЧЕН"
      else "ОТКЛЮЧЕН"

    for
      _ <- ctx.ui.println(s"${idx + 1}. ${source.path} [$status]")
      _ <- ctx.ui.println(
        s"   Последняя копия: ${source.lastBackup.map(formatMinute).getOrElse("—")}"
      )
    yield ()

  private def showSources(
                           ctx: AppContext,
                           sources: List[Source]
                         ): IO[Unit] =
    for
      _ <- ctx.ui.println("Текущие источники:")
      _ <- sources.zipWithIndex.foldLeft(IO(())) {
        case (acc, (source, idx)) =>
          acc.flatMap(_ => showSource(ctx, source, idx))
      }
    yield ()

  private def showUpdatedSources(
                                  ctx: AppContext,
                                  sources: List[Source]
                                ): IO[Unit] =
    sources.zipWithIndex.foldLeft(IO(())) {
      case (acc, (source, idx)) =>
        val status =
          if source.enabled then "включен"
          else "ОТКЛЮЧЕН"

        acc.flatMap { _ =>
          ctx.ui.println(
            s"  ${idx + 1}. ${source.path} [$status]"
          )
        }
    }

  private def showManagementMenu(
                                  ctx: AppContext
                                ): IO[Unit] =
    for
      _ <- ctx.ui.println("\nУправление:")
      _ <- ctx.ui.println("1. Добавить")
      _ <- ctx.ui.println("2. Отключить/Включить")
      _ <- ctx.ui.println("3. Удалить")
      _ <- ctx.ui.println("4. Изменить настройки")
      _ <- ctx.ui.println("0. Назад")
      _ <- ctx.ui.print("Выбор: ")
    yield ()

  private def readAction(
                          ctx: AppContext,
                          session: StorageSession
                        ): IO[Either[ParseError, SourceAction]] =
    for
      choice <- ctx.ui.readLineTrimmed()

      action <- SourceAction.parseKind(choice) match
        case Left(err) =>
          IO(Left(err))

        case Right(SourceAction.Kind.Add) =>
          IO(Right(SourceAction.Add))

        case Right(SourceAction.Kind.Back) =>
          IO(Right(SourceAction.Back))

        case Right(kind) =>
          for
            _ <- ctx.ui.print("Введите номер источника: ")
            input <- ctx.ui.readLineTrimmed()
          yield SourceAction.parseIndex(input, session.sources.size)
            .map(idx => SourceAction.combine(kind, idx))
    yield action

  private def performAction(
                             ctx: AppContext,
                             session: StorageSession,
                             action: SourceAction
                           ): IO[Either[AppError, StorageSession]] =
    action match
      case SourceAction.Toggle(idx) =>
        IO(BusinessLogic.toggleSource(session, idx))

      case SourceAction.Remove(idx) =>
        IO(BusinessLogic.removeSource(session, idx))

      case SourceAction.Add =>
        for
          _ <- ctx.ui.println("Введите путь к папке:")
          path <- ctx.ui.readLineTrimmed()
        yield BusinessLogic.addSource(session, Paths.get(path))

      case SourceAction.Edit(idx) =>
        val source = session.sources(idx - 1)

        for
          _ <- ctx.ui.println(
            s"Включать вложенные каталоги? (y/n) (сейчас: ${source.recursive}):"
          )
          recursiveInput <- ctx.ui.readLineTrimmed()

          _ <- ctx.ui.println(
            s"Исключения через запятую (сейчас: ${source.exclusions.map(_.pattern).mkString(", ")}):"
          )
          exclusionsInput <- ctx.ui.readLineTrimmed()

          newExclusions =
            if exclusionsInput.isEmpty then Nil
            else exclusionsInput.split(",").map(s => Glob(s.trim)).toList

        yield BusinessLogic.editSource(
          session,
          idx,
          recursiveInput.toLowerCase == "y",
          newExclusions
        )

      case SourceAction.Back =>
        IO(Right(session))


  private def handleActionResult(
                                  state: AppState,
                                  ctx: AppContext,
                                  session: StorageSession,
                                  result: Either[AppError, StorageSession]
                                ): IO[AppState] =
    result match
      case Left(err) =>
        ctx.ui.println(s"Ошибка: ${err.message}")
          .map(_ => state)

      case Right(updated) =>
        if updated.sources != session.sources then
          IO {
            ctx.storage.saveSession(
              updated,
              Map.empty,
              session.key,
              ctx.config
            )
          }.flatMap {
            case Right(_) =>
              for
                _ <- ctx.ui.println("Источники обновлены.")
                _ <- ctx.logger.info("Конфигурация источников сохранена")
                _ <- showUpdatedSources(ctx, updated.sources)
              yield AppState.Opened(updated)

            case Left(err) =>
              for
                _ <- ctx.ui.println(s"Ошибка сохранения: ${err.message}")
                _ <- ctx.logger.error(
                  s"Не удалось сохранить источники: ${err.message}"
                )
              yield state
          }
        else
          IO(AppState.Opened(updated))