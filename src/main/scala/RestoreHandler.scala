import java.nio.file.{Files, Path, Paths}

class RestoreHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        if session.versions.isEmpty then
          ctx.ui.println("Версий пока нет.")
            .map(_ => state)
        else
          startRestore(state, session, ctx)

      case AppState.NoStorage =>
        for
          _ <- ctx.ui.println("Сначала откройте или создайте хранилище.")
          _ <- ctx.logger.warn("Команда отклонена: хранилище не открыто")
        yield state

  private def doRestore(
                         session: StorageSession,
                         entry: FileEntry,
                         destPath: Path,
                         restored: Int,
                         skipped: Int,
                         ctx: AppContext
                       ): IO[(Int, Int)] =
    IO {
      ctx.storage.extractFile(
        session.storageFile,
        entry.hash,
        destPath,
        session.key
      )
    }.flatMap { result =>
      handleRestoreResult(
        entry,
        restored,
        skipped,
        result,
        ctx
      )
    }

  private def showVersions(
                            session: StorageSession,
                            ctx: AppContext
                          ): IO[Unit] =
    for
      _ <- ctx.ui.println("Доступные версии:")
      _ <- ctx.ui.println("  0 - Последняя (текущая)")
      _ <- session.versions.foldLeft(IO(())) {
        case (acc, v) =>
          acc.flatMap { _ =>
            ctx.ui.println(
              s"  ${v.id.value.toInt} - ${v.createdAt.toString.take(19)}"
            )
          }
      }
    yield ()

  private def resolveVersion(
                              state: AppState,
                              session: StorageSession,
                              vChoice: String,
                              ctx: AppContext
                            ): IO[Either[AppError, Manifest]] =
    IO {
      BusinessLogic.resolveManifest(session, vChoice)
    }

  private def handleResolveError(
                                  state: AppState,
                                  err: AppError,
                                  ctx: AppContext
                                ): IO[AppState] =
    for
      _ <- ctx.ui.println(err.message)
      _ <- ctx.logger.warn(s"Ошибка восстановления: ${err.message}")
    yield state

  private def readDestination(ctx: AppContext): IO[Path] =
    for
      _ <- ctx.ui.println("Каталог назначения:")
      destInput <- ctx.ui.readLineTrimmed()
      destRoot = Paths.get(destInput)
    yield destRoot

  private def shouldConfirmOverwrite(
                                      destPath: Path,
                                      ctx: AppContext
                                    ): IO[Boolean] =
    IO {
      Files.exists(destPath) && ctx.config.confirmBeforeRestoreOverwrite
    }

  private def confirmOverwrite(
                                entry: FileEntry,
                                ctx: AppContext
                              ): IO[Boolean] =
    for
      _ <- ctx.ui.print(
        s"'${entry.relPath.value}' существует. Перезаписать? (y/n): "
      )
      answer <- ctx.ui.readLineTrimmed()
    yield answer.toLowerCase == "y"

  private def skipRestore(
                           entry: FileEntry,
                           restored: Int,
                           skipped: Int,
                           ctx: AppContext
                         ): IO[(Int, Int)] =
    ctx.logger.info(
      s"Восстановление пропущено: ${entry.relPath.value}"
    ).map(_ => (restored, skipped + 1))

  private def restoreFile(
                           session: StorageSession,
                           entry: FileEntry,
                           destPath: Path,
                           restored: Int,
                           skipped: Int,
                           ctx: AppContext
                         ): IO[(Int, Int)] =
    doRestore(
      session,
      entry,
      destPath,
      restored,
      skipped,
      ctx
    )

  private def handleRestoreResult(
                                   entry: FileEntry,
                                   restored: Int,
                                   skipped: Int,
                                   result: Either[AppError, Unit],
                                   ctx: AppContext
                                 ): IO[(Int, Int)] =
    result match
      case Right(_) =>
        ctx.logger.info(
          s"Восстановлен файл: ${entry.relPath.value}"
        ).map(_ => (restored + 1, skipped))

      case Left(err) =>
        for
          _ <- ctx.ui.println(
            s"Ошибка ${entry.relPath.value}: ${err.message}"
          )
          _ <- ctx.logger.error(
            s"Не удалось восстановить ${entry.relPath.value}: ${err.message}"
          )
        yield (restored, skipped + 1)

  private def processFile(
                           session: StorageSession,
                           entry: FileEntry,
                           destRoot: Path,
                           restored: Int,
                           skipped: Int,
                           ctx: AppContext
                         ): IO[(Int, Int)] =
    val destPath = destRoot.resolve(entry.relPath.value)

    for
      existsAndConfirm <- shouldConfirmOverwrite(destPath, ctx)
      result <-
        if existsAndConfirm then
          confirmOverwrite(entry, ctx).flatMap {
            case true =>
              restoreFile(session, entry, destPath, restored, skipped, ctx)
            case false =>
              skipRestore(entry, restored, skipped, ctx)
          }
        else
          restoreFile(session, entry, destPath, restored, skipped, ctx)
    yield result

  private def processFiles(
                            session: StorageSession,
                            targetManifest: Manifest,
                            destRoot: Path,
                            ctx: AppContext
                          ): IO[(Int, Int)] =
    targetManifest.files.values.foldLeft(IO((0, 0))) {
      case (acc, entry) =>
        acc.flatMap { case (restored, skipped) =>
          processFile(
            session,
            entry,
            destRoot,
            restored,
            skipped,
            ctx
          )
        }
    }

  private def finishRestore(
                             state: AppState,
                             restoredCount: Int,
                             skippedCount: Int,
                             ctx: AppContext
                           ): IO[AppState] =
    for
      _ <- ctx.ui.println(
        s"Восстановлено: $restoredCount, Пропущено: $skippedCount"
      )
      _ <- ctx.logger.info(
        s"Восстановление завершено. Успешно: $restoredCount, Пропущено: $skippedCount"
      )
    yield state

  private def performRestore(
                              state: AppState,
                              session: StorageSession,
                              targetManifest: Manifest,
                              destRoot: Path,
                              ctx: AppContext
                            ): IO[AppState] =
    for
      _ <- ctx.logger.info(s"Начало восстановления в $destRoot")
      counts <- processFiles(session, targetManifest, destRoot, ctx)
      newState <- finishRestore(state, counts._1, counts._2, ctx)
    yield newState

  private def handleResolvedManifest(
                                      state: AppState,
                                      session: StorageSession,
                                      targetManifest: Manifest,
                                      ctx: AppContext
                                    ): IO[AppState] =
    for
      destRoot <- readDestination(ctx)
      newState <- performRestore(
        state,
        session,
        targetManifest,
        destRoot,
        ctx
      )
    yield newState

  private def handleVersionResult(
                                   state: AppState,
                                   session: StorageSession,
                                   result: Either[AppError, Manifest],
                                   ctx: AppContext
                                 ): IO[AppState] =
    result match
      case Left(err) =>
        handleResolveError(state, err, ctx)

      case Right(targetManifest) =>
        handleResolvedManifest(state, session, targetManifest, ctx)

  private def startRestore(
                            state: AppState,
                            session: StorageSession,
                            ctx: AppContext
                          ): IO[AppState] =
    for
      _ <- showVersions(session, ctx)
      _ <- ctx.ui.print("Номер версии: ")
      vChoice <- ctx.ui.readLineTrimmed()
      result <- resolveVersion(state, session, vChoice, ctx)
      newState <- handleVersionResult(state, session, result, ctx)
    yield newState
