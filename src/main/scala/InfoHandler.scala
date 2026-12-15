class InfoHandler extends CommandHandler:
  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        BusinessLogic.infoLines(session)
          .foldLeft(IO(state)) { (acc, line) =>
            acc.flatMap { _ =>
              ctx.ui.println(line).map(_ => state)
            }
          }

      case AppState.NoStorage =>
        for
          _ <- ctx.ui.println("Сначала откройте или создайте хранилище.")
          _ <- ctx.logger.warn("Команда отклонена: хранилище не открыто")
        yield state