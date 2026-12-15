import BusinessLogic.BackupPlan

class BackupHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        if session.sources.isEmpty then
          handleNoSources(state, ctx)
        else
          scanAndProcess(state, session, ctx)

      case AppState.NoStorage =>
        handleNoStorage(state, ctx)

  private def handleNoSources(
                               state: AppState,
                               ctx: AppContext
                             ): IO[AppState] =
    ctx.ui.println("Нет источников.")
      .map(_ => state)

  private def handleNoStorage(
                               state: AppState,
                               ctx: AppContext
                             ): IO[AppState] =
    for
      _ <- ctx.ui.println("Сначала откройте или создайте хранилище.")
      _ <- ctx.logger.warn("Команда отклонена: хранилище не открыто")
    yield state

  private def scanAndCompare(
                              session: StorageSession,
                              ctx: AppContext
                            ): IO[(ScanResult, List[Change], ChangeStats)] =
    for
      _ <- ctx.ui.println("Сканирование перед копированием...")
      _ <- ctx.logger.info("Начало резервного копирования")
      result <- IO(ctx.scanner.scan(session.sources))
      changes = Differ.diff(session.manifest, result, session.sources)
      stats = ChangeStats.from(changes)
    yield (result, changes, stats)

  private def handleNoChanges(
                               state: AppState,
                               ctx: AppContext
                             ): IO[AppState] =
    for
      _ <- ctx.ui.println("Нет новых данных для сохранения.")
      _ <- ctx.logger.info("Копирование отменено. Нет изменений.")
    yield state

  private def checkStorageSpace(
                                 session: StorageSession,
                                 stats: ChangeStats,
                                 ctx: AppContext
                               ): IO[Either[AppError, Long]] =
    BusinessLogic.getUsableSpace(session.storageFile)

  private def handleStorageError(
                                  state: AppState,
                                  err: AppError,
                                  ctx: AppContext
                                ): IO[AppState] =
    for
      _ <- ctx.ui.println(s"Ошибка проверки свободного места: ${err.message}")
      _ <- ctx.logger.error(
        s"Ошибка проверки свободного места: ${err.message}"
      )
    yield state

  private def handleInsufficientSpace(
                                       state: AppState,
                                       ctx: AppContext
                                     ): IO[AppState] =
    for
      _ <- ctx.ui.println("Недостаточно свободного места на диске.")
      _ <- ctx.logger.error(
        "Ошибка копирования: недостаточно места на диске"
      )
    yield state

  private def confirmBackup(ctx: AppContext): IO[Boolean] =
    if ctx.config.confirmBeforeBackup then
      for
        _ <- ctx.ui.print("Продолжить? (y/n): ")
        answer <- ctx.ui.readLineTrimmed()
        confirmed <-
          if answer.toLowerCase == "y" then
            IO(true)
          else
            ctx.logger.info("Копирование отменено пользователем")
              .map(_ => false)
      yield confirmed
    else
      IO(true)

  private def createBackupPlan(
                                session: StorageSession,
                                changes: List[Change],
                                problems: List[Change]
                              ): IO[BackupPlan] =
    BusinessLogic.planBackup(session, changes, problems)

  private def saveBackupPlan(
                              plan: BackupPlan,
                              session: StorageSession,
                              ctx: AppContext
                            ) =
    for
      _ <- ctx.ui.println("Запись данных...")
      result <- IO {
        ctx.storage.saveSession(
          plan.newSession,
          plan.filesToAdd,
          session.key,
          ctx.config
        )
      }
    yield result

  private def handleBackupSuccess(
                                   state: AppState,
                                   plan: BackupPlan,
                                   problems: List[Change],
                                   ctx: AppContext
                                 ): IO[AppState] =
    val successCount =
      plan.stats.added +
        plan.stats.modified +
        plan.stats.renamed

    val failCount = problems.size
    for
      _ <- ctx.ui.println(
        s"Резервное копирование завершено. Версия: ${plan.newSession.manifest.version.value}"
      )
      _ <- ctx.logger.info(
        s"Копирование завершено. Версия: ${plan.newSession.manifest.version.value}. Успешно: $successCount, Проблемных: $failCount"
      )
    yield AppState.Opened(plan.newSession)

  private def handleBackupError(
                                 state: AppState,
                                 err: AppError,
                                 ctx: AppContext
                               ): IO[AppState] =
    for
      _ <- ctx.ui.println(s"Ошибка записи: ${err.message}")
      _ <- ctx.logger.error(s"Ошибка копирования: ${err.message}")
    yield state

  private def handleSaveResult(
                                state: AppState,
                                plan: BackupPlan,
                                problems: List[Change],
                                ctx: AppContext,
                                result: Either[AppError, Unit]
                              ): IO[AppState] =
    result match
      case Right(_) =>
        handleBackupSuccess(state, plan, problems, ctx)

      case Left(err) =>
        handleBackupError(state, err, ctx)

  private def performBackup(
                             state: AppState,
                             session: StorageSession,
                             changes: List[Change],
                             problems: List[Change],
                             ctx: AppContext
                           ): IO[AppState] =
    for
      plan <- createBackupPlan(session, changes, problems)
      saveResult <- saveBackupPlan(plan, session, ctx)
      newState <- handleSaveResult(
        state,
        plan,
        problems,
        ctx,
        saveResult
      )
    yield newState

  private def processStorageSpace(
                                   state: AppState,
                                   session: StorageSession,
                                   changes: List[Change],
                                   problems: List[Change],
                                   stats: ChangeStats,
                                   ctx: AppContext,
                                   result: Either[AppError, Long]
                                 ): IO[AppState] =
    result match
      case Left(err) =>
        handleStorageError(state, err, ctx)

      case Right(usableSpace) if stats.newBytes > usableSpace =>
        handleInsufficientSpace(state, ctx)

      case Right(_) =>
        confirmBackup(ctx).flatMap {
          case false =>
            IO(state)

          case true =>
            performBackup(state, session, changes, problems, ctx)
        }

  private def processChanges(
                              state: AppState,
                              session: StorageSession,
                              result: ScanResult,
                              changes: List[Change],
                              stats: ChangeStats,
                              ctx: AppContext
                            ): IO[AppState] =
    if stats.isEmpty && result.problems.isEmpty then
      handleNoChanges(state, ctx)
    else
      for
        _ <- ctx.ui.println(
          s"Обнаружено: +${stats.added}, ~${stats.modified}, -${stats.removed}, пер.: ${stats.renamed}"
        )
        spaceResult <- checkStorageSpace(session, stats, ctx)
        newState <- processStorageSpace(
          state,
          session,
          changes,
          result.problems,
          stats,
          ctx,
          spaceResult
        )
      yield newState

  private def scanAndProcess(
                              state: AppState,
                              session: StorageSession,
                              ctx: AppContext
                            ): IO[AppState] =
    for
      scanResult <- scanAndCompare(session, ctx)
      newState <- processChanges(
        state,
        session,
        scanResult._1,
        scanResult._2,
        scanResult._3,
        ctx
      )
    yield newState