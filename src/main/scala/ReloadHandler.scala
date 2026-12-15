import java.nio.file.Paths

class ReloadHandler extends CommandHandler:

  private val configPath = Paths.get("src/main/scala/config.json")

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    ctx.ui.println("Перезагрузка конфигурации...")
      .flatMap { _ =>
        IO {
          BusinessLogic.reload(configPath)
        }
      }
      .flatMap {
        case Right((newCfg, newScanner)) =>
          IO {
            ctx.config = newCfg
            ctx.scanner = newScanner
          }
            .flatMap { _ =>
              ctx.logger.info("Конфигурация перезагружена и применена")
            }
            .flatMap { _ =>
              ctx.ui.println("Конфигурация перезагружена и применена.")
            }
            .map(_ => state)

        case Left(err) =>
          ctx.logger.error(
              s"Не удалось перезагрузить конфигурацию: ${err.message}"
            )
            .flatMap { _ =>
              ctx.ui.println(s"Ошибка перезагрузки: ${err.message}")
            }
            .map(_ => state)
      }