import java.nio.file.Paths
import java.time.Instant

class SourcesHandler extends CommandHandler:
  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        ctx.ui.println("Текущие источники:")
          .flatMap { _ =>
            session.sources.zipWithIndex.foldLeft(IO(())) {
              case (acc, (s, idx)) =>
                acc.flatMap { _ =>
                  val status = if s.enabled then "ВКЛЮЧЕН" else "ОТКЛЮЧЕН"

                  ctx.ui.println(s"${idx + 1}. ${s.path} [$status]")
                    .flatMap { _ =>
                      ctx.ui.println(
                        s"   Последняя копия: ${s.lastBackup.map(formatMinute).getOrElse("—")}"
                      )
                    }
                }
            }
              .flatMap { _ =>
                ctx.ui.println("\nУправление:")
                  .flatMap(_ => ctx.ui.println("1. Добавить"))
                  .flatMap(_ => ctx.ui.println("2. Отключить/Включить"))
                  .flatMap(_ => ctx.ui.println("3. Удалить"))
                  .flatMap(_ => ctx.ui.println("4. Изменить настройки"))
                  .flatMap(_ => ctx.ui.println("0. Назад"))
                  .flatMap(_ => ctx.ui.print("Выбор: "))
              }
          }
          .flatMap { _ =>
            ctx.ui.readLineTrimmed()
          }
          .flatMap { choice =>
            SourceAction.parseKind(choice) match
              case Left(err) =>
                IO(Left(err))

              case Right(SourceAction.Kind.Add) =>
                IO(Right(SourceAction.Add))

              case Right(SourceAction.Kind.Back) =>
                IO(Right(SourceAction.Back))

              case Right(kind) =>
                ctx.ui.print("Введите номер источника: ")
                  .flatMap { _ =>
                    ctx.ui.readLineTrimmed()
                  }
                  .flatMap { input =>
                    IO {
                      SourceAction.parseIndex(input, session.sources.size)
                        .map(idx => SourceAction.combine(kind, idx))
                    }
                  }
          }
          .flatMap {
            case Left(parseErr) =>
              ctx.ui.println(ParseErrorRender.render(parseErr))
                .map(_ => state)

            case Right(SourceAction.Back) =>
              IO(state)

            case Right(action) =>
              action match
                case SourceAction.Toggle(idx) =>
                  IO(BusinessLogic.toggleSource(session, idx))

                case SourceAction.Remove(idx) =>
                  IO(BusinessLogic.removeSource(session, idx))

                case SourceAction.Add =>
                  ctx.ui.println("Введите путь к папке:")
                    .flatMap { _ =>
                      ctx.ui.readLineTrimmed()
                    }
                    .flatMap { path =>
                      IO {
                        BusinessLogic.addSource(session, Paths.get(path))
                      }
                    }

                case SourceAction.Edit(idx) =>
                  val src = session.sources(idx - 1)

                  ctx.ui.println(
                      s"Включать вложенные каталоги? (y/n) (сейчас: ${src.recursive}):"
                    )
                    .flatMap { _ =>
                      ctx.ui.readLineTrimmed()
                    }
                    .flatMap { recInput =>
                      val newRec = recInput.toLowerCase == "y"

                      ctx.ui.println(
                          s"Исключения через запятую (сейчас: ${src.exclusions.map(_.pattern).mkString(", ")}):"
                        )
                        .flatMap { _ =>
                          ctx.ui.readLineTrimmed()
                        }
                        .flatMap { exStr =>
                          val newExclusions =
                            if exStr.isEmpty then Nil
                            else exStr.split(",").map(s => Glob(s.trim)).toList

                          IO {
                            BusinessLogic.editSource(session, idx, newRec, newExclusions)
                          }
                        }
                    }

                case SourceAction.Back =>
                  IO(Right(session))

                case _ =>
                  IO(Right(session))

            .flatMap {
              case Left(err) =>
                ctx.ui.println(s"Ошибка: ${err.message}")
                  .map(_ => state)

              case Right(updated) =>
                if updated.sources != session.sources then
                  IO {
                    ctx.storage.saveSession(updated, Map.empty, session.key, ctx.config)
                  }
                    .flatMap {
                      case Right(_) =>
                        ctx.ui.println("Источники обновлены.")
                          .flatMap { _ =>
                            IO {
                              ctx.logger.info("Конфигурация источников сохранена")
                            }
                          }
                          .flatMap { _ =>
                            updated.sources.zipWithIndex.foldLeft(IO(())) {
                              case (acc, (s, idx)) =>
                                acc.flatMap { _ =>
                                  val status = if s.enabled then "включен" else "ОТКЛЮЧЕН"
                                  ctx.ui.println(s"  ${idx + 1}. ${s.path} [$status]")
                                }
                            }
                          }
                          .map(_ => AppState.Opened(updated))

                      case Left(err) =>
                        ctx.ui.println(s"Ошибка сохранения: ${err.message}")
                          .flatMap { _ =>
                            IO {
                              ctx.logger.error(
                                s"Не удалось сохранить источники: ${err.message}"
                              )
                            }
                          }
                          .map(_ => state)
                    }
                else
                  IO(AppState.Opened(updated))
            }
          }

  private def formatMinute(i: Instant): String =
    i.toString.take(16).replace("T", " ")