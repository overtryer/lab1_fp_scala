class VersionsHandler extends CommandHandler:
  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        BusinessLogic.versionsLines(session.versions)
          .foldLeft(IO(state)) { (acc, line) =>
            acc.flatMap(_ => ctx.ui.println(line).map(_ => state))
          }

      case AppState.NoStorage =>
        ctx.ui.println("Сначала откройте или создайте хранилище.")
          .flatMap(_ =>
            ctx.logger.warn("Команда отклонена: хранилище не открыто")
              .map(_ => state)
          )