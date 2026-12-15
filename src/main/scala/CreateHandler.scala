import java.nio.file.{FileSystems, Path, Paths}
import scala.jdk.CollectionConverters.*
import javax.crypto.spec.SecretKeySpec

class CreateHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    for
      _ <- ctx.logger.info("Начало создания хранилища")
      selection <- selectStoragePath(ctx)
      newState <- selection match
        case None => IO(state)
        case Some((path, storeName)) =>
          createWithOptions(state, ctx, path, storeName)
    yield newState

  private def selectStoragePath(
                                 ctx: AppContext
                               ): IO[Option[(Path, String)]] =
    for
      roots <- IO {
        FileSystems.getDefault.getRootDirectories.asScala.toList
      }

      _ <- ctx.ui.println("Доступные устройства:")
      _ <- showRoots(ctx, roots)

      _ <- ctx.ui.print("Выберите устройство (номер): ")
      driveInput <- ctx.ui.readLineTrimmed()

      result <-
        val driveIdx = driveInput.toIntOption.getOrElse(0) - 1

        if driveIdx < 0 || driveIdx >= roots.size then
          ctx.ui.println("Неверный выбор устройства.")
            .map(_ => None)
        else
          readStorageName(ctx, roots(driveIdx))
    yield result

  private def showRoots(
                         ctx: AppContext,
                         roots: List[Path]
                       ): IO[Unit] =
    roots.zipWithIndex.foldLeft(IO(())) {
      case (acc, (root, idx)) =>
        for
          _ <- acc
          _ <- ctx.ui.println(s"  ${idx + 1}. $root")
        yield ()
    }

  private def readStorageName(
                               ctx: AppContext,
                               root: Path
                             ): IO[Option[(Path, String)]] =
    for
      _ <- ctx.ui.println(
        "Введите имя файла хранилища (например, backup.store):"
      )
      fileName <- ctx.ui.readLineTrimmed()

      result <-
        if fileName.isEmpty then
          IO(None)
        else
          readStoreName(ctx, root.resolve(fileName))
    yield result

  private def readStoreName(
                             ctx: AppContext,
                             path: Path
                           ): IO[Option[(Path, String)]] =
    for
      _ <- ctx.ui.println("Введите название хранилища:")
      storeName <- ctx.ui.readLineTrimmed()
    yield
      if storeName.isEmpty then None
      else Some((path, storeName))

  private def createWithOptions(
                                 state: AppState,
                                 ctx: AppContext,
                                 path: Path,
                                 storeName: String
                               ): IO[AppState] =
    for
      _ <- ctx.ui.println("Использовать шифрование? (y/n):")
      encryptionInput <- ctx.ui.readLineTrimmed()

      result <-
        if encryptionInput.toLowerCase == "y" then
          configureEncryption(state, ctx, path, storeName)
        else
          createWithSources(state, ctx, path, storeName, false, None)
    yield result

  private def configureEncryption(
                                   state: AppState,
                                   ctx: AppContext,
                                   path: Path,
                                   storeName: String
                                 ): IO[AppState] =
    for
      _ <- ctx.ui.println(
        "Способ хранения ключа: 1 - в файл, 2 - показать пользователю"
      )
      choice <- ctx.ui.readLineTrimmed()

      keyData <- IO {
        val keyStr = Crypto.generateKey()
        val keyOpt = Crypto.parseKey(keyStr.value).toOption
        (keyStr.value, keyOpt)
      }

      result <-
        val (keyValue, keyOpt) = keyData

        if choice == "1" then
          saveKeyToFile(
            state,
            ctx,
            path,
            storeName,
            keyValue,
            keyOpt
          )
        else
          showKeyAndConfirm(
            state,
            ctx,
            path,
            storeName,
            keyValue,
            keyOpt
          )
    yield result

  private def saveKeyToFile(
                             state: AppState,
                             ctx: AppContext,
                             path: Path,
                             storeName: String,
                             keyValue: String,
                             keyOpt: Option[SecretKeySpec]
                           ): IO[AppState] =
    val keyDir = Paths.get(ctx.config.keyDirectory)

    for
      saveResult <- IO {
        BusinessLogic.saveKeyToFile(
          keyDir,
          s"${path.getFileName}.key",
          keyValue
        )
      }

      result <-
        saveResult match
          case Right(keyFile) =>
            for
              _ <- ctx.ui.println(
                s"Ключ сохранен в: ${keyFile.toAbsolutePath}"
              )
              _ <- ctx.logger.info(
                s"Ключ шифрования сохранен в файл: $keyFile"
              )
              newState <- createWithSources(
                state,
                ctx,
                path,
                storeName,
                true,
                keyOpt
              )
            yield newState

          case Left(err) =>
            for
              _ <- ctx.ui.println(s"Ошибка сохранения ключа: ${err.message}")
              _ <- ctx.logger.error(
                s"Не удалось сохранить ключ: ${err.message}"
              )
            yield state
    yield result

  private def showKeyAndConfirm(
                                 state: AppState,
                                 ctx: AppContext,
                                 path: Path,
                                 storeName: String,
                                 keyValue: String,
                                 keyOpt: Option[SecretKeySpec]
                               ): IO[AppState] =
    for
      _ <- ctx.ui.println(s"КЛЮЧ: $keyValue")
      _ <- ctx.ui.println("Подтвердите, что ключ сохранен (y):")
      confirmation <- ctx.ui.readLineTrimmed()

      result <-
        if confirmation.toLowerCase != "y" then
          ctx.logger.info("Создание хранилища отменено пользователем")
            .map(_ => state)
        else
          createWithSources(
            state,
            ctx,
            path,
            storeName,
            true,
            keyOpt
          )
    yield result

  private def addSource(
                         sourcesList: List[Source],
                         path: String
                       ): List[Source] =
    val newId = SourceId(
      sourcesList.map(_.id.value).maxOption.getOrElse(0L) + 1L
    )

    sourcesList :+ Source(newId, Paths.get(path))

  private def collectSources(
                              ctx: AppContext,
                              sourcesList: List[Source]
                            ): IO[List[Source]] =
    for
      _ <- ctx.ui.print(s"Путь к источнику ${sourcesList.size + 1}: ")
      path <- ctx.ui.readLineTrimmed()

      result <-
        if path.isEmpty then
          IO(sourcesList)
        else
          collectSources(ctx, addSource(sourcesList, path))
    yield result

  private def performCreation(
                               ctx: AppContext,
                               path: Path,
                               storeName: String,
                               isEncrypted: Boolean,
                               sourcesList: List[Source],
                               keyOpt: Option[SecretKeySpec]
                             ): IO[Either[AppError, StorageSession]] =
    IO {
      BusinessLogic.createStorage(
        ctx.storage,
        path,
        storeName,
        isEncrypted,
        sourcesList,
        keyOpt
      )
    }

  private def handleCreationResult(
                                    state: AppState,
                                    ctx: AppContext,
                                    path: Path,
                                    sourcesList: List[Source],
                                    isEncrypted: Boolean,
                                    creationResult: Either[AppError, StorageSession]
                                  ): IO[AppState] =
    creationResult match
      case Right(newSession) =>
        for
          _ <- ctx.ui.println(
            s"Хранилище создано по пути: ${path.toAbsolutePath}"
          )
          _ <- ctx.logger.info(
            s"Создано хранилище: $path, Источников: ${sourcesList.size}, Шифрование: $isEncrypted"
          )
        yield AppState.Opened(newSession)

      case Left(err) =>
        for
          _ <- ctx.ui.println(s"Ошибка: ${err.message}")
          _ <- ctx.logger.error(
            s"Ошибка создания хранилища: ${err.message}"
          )
        yield state

  private def createWithSources(
                                 state: AppState,
                                 ctx: AppContext,
                                 path: Path,
                                 storeName: String,
                                 isEncrypted: Boolean,
                                 keyOpt: Option[SecretKeySpec]
                               ): IO[AppState] =
    for
      _ <- ctx.ui.println(
        "Добавьте первоначальные источники (пути к папкам). Оставьте пустым для завершения:"
      )

      sourcesList <- collectSources(ctx, List.empty)

      creationResult <- performCreation(
        ctx,
        path,
        storeName,
        isEncrypted,
        sourcesList,
        keyOpt
      )

      newState <- handleCreationResult(
        state,
        ctx,
        path,
        sourcesList,
        isEncrypted,
        creationResult
      )
    yield newState