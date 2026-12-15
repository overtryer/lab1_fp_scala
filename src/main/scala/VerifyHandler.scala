class VerifyHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        startVerification(state, session, ctx)

      case AppState.NoStorage =>
        handleNoStorage(state, ctx)

  private def runVerification(
                               session: StorageSession,
                               ctx: AppContext
                             ): IO[List[String]] =
    for
      _ <- ctx.ui.println("Проверка целостности...")
      _ <- ctx.logger.info("Начало проверки целостности")
      errors <- BusinessLogic.verifyFiles(ctx.storage, session, ctx.scanner)
    yield errors

  private def handleVerificationSuccess(
                                         state: AppState,
                                         session: StorageSession,
                                         ctx: AppContext
                                       ): IO[AppState] =
    for
      _ <- ctx.ui.println(
        s"Целостность в порядке. Проверено: ${session.manifest.files.size}"
      )
      _ <- ctx.logger.info(
        s"Проверка целостности пройдена. Проверено: ${session.manifest.files.size}"
      )
    yield state

  private def handleVerificationErrors(
                                        state: AppState,
                                        errors: List[String],
                                        session: StorageSession,
                                        ctx: AppContext
                                      ): IO[AppState] =
    for
      _ <- errors.foldLeft(IO(())) { (acc, msg) =>
        acc.flatMap { _ =>
          ctx.ui.println(msg)
            .flatMap(_ => ctx.logger.error(msg))
        }
      }
      _ <- ctx.ui.println(
        s"Ошибок: ${errors.size} из ${session.manifest.files.size}"
      )
      _ <- ctx.logger.error(
        s"Проверка целостности завершилась с ${errors.size} ошибками"
      )
    yield state

  private def handleVerificationResult(
                                        state: AppState,
                                        errors: List[String],
                                        session: StorageSession,
                                        ctx: AppContext
                                      ): IO[AppState] =
    if errors.isEmpty then
      handleVerificationSuccess(state, session, ctx)
    else
      handleVerificationErrors(state, errors, session, ctx)

  private def startVerification(
                                 state: AppState,
                                 session: StorageSession,
                                 ctx: AppContext
                               ): IO[AppState] =
    for
      errors <- runVerification(session, ctx)
      result <- handleVerificationResult(state, errors, session, ctx)
    yield result

  private def handleNoStorage(
                               state: AppState,
                               ctx: AppContext
                             ): IO[AppState] =
    for
      _ <- ctx.ui.println("Сначала откройте или создайте хранилище.")
      _ <- ctx.logger.warn("Команда отклонена: хранилище не открыто")
    yield state