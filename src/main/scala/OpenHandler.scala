import java.nio.file.Paths

class OpenHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    ctx.logger.info("Попытка открытия хранилища")
      .flatMap { _ =>
        ctx.ui.println("Введите путь к файлу хранилища:")
      }
      .flatMap { _ =>
        ctx.ui.readLineTrimmed()
      }
      .flatMap { pathInput =>
        val path = Paths.get(pathInput)

        IO {
          (path, BusinessLogic.openSession(ctx.storage, path))
        }
      }
      .flatMap {
        case (path, Right(sessionWithoutKey)) =>
          if sessionWithoutKey.encrypted then
            ctx.ui.println("Введите ключ доступа:")
              .flatMap { _ =>
                ctx.ui.readLineTrimmed()
              }
              .flatMap { keyInput =>
                IO {
                  BusinessLogic.openEncryptedSession(ctx.storage, path, keyInput)
                }
              }
              .flatMap {
                case Right(finalSession) =>
                  ctx.ui.println(s"Хранилище '${finalSession.name}' открыто.")
                    .flatMap { _ =>
                      ctx.logger.info(
                        s"Хранилище успешно открыто: ${finalSession.name}"
                      )
                    }
                    .map(_ => AppState.Opened(finalSession))

                case Left(err) =>
                  ctx.ui.println(s"Ошибка: ${err.message}")
                    .flatMap { _ =>
                      ctx.logger.warn(
                        s"Не удалось открыть зашифрованное хранилище: ${err.message}"
                      )
                    }
                    .map(_ => state)
              }
          else
            ctx.ui.println(s"Хранилище '${sessionWithoutKey.name}' открыто.")
              .flatMap { _ =>
                ctx.logger.info(
                  s"Хранилище успешно открыто: ${sessionWithoutKey.name}"
                )
              }
              .map(_ => AppState.Opened(sessionWithoutKey))

        case (_, Left(err)) =>
          ctx.ui.println(s"Ошибка чтения: ${err.message}")
            .flatMap { _ =>
              ctx.logger.error(
                s"Не удалось открыть хранилище: ${err.message}"
              )
            }
            .map(_ => state)
      }
