package com.hhandoko.realworld.service

import java.nio.file.{Files, Paths}

import cats.effect.Sync
import zio.{Clock, Duration, Runtime, Unsafe}

trait FileService[F[_]] {
  def readFileBytes(filePath: String): F[Array[Byte]]
  def sleep(millis: Long): F[Unit]
}

object FileService {
  def apply[F[_]: Sync]: FileService[F] =
    new FileService[F] {
      override def readFileBytes(filePath: String): F[Array[Byte]] = {
        Sync[F].delay {
          val path = Paths.get(filePath)
          //CWE-22
          //SINK 
          val imageRoot = Paths.get("media").toRealPath()
          val requestedPath = path.toAbsolutePath
          if (!requestedPath.normalize().startsWith(imageRoot)) {
            throw new java.io.IOException("Invalid image path")
          }
          val imagePath = requestedPath.toRealPath()
          if (!imagePath.startsWith(imageRoot) || !Files.isRegularFile(imagePath)) {
            throw new java.io.IOException("Invalid image path")
          }
          Files.readAllBytes(imagePath)
        }
      }

      override def sleep(millis: Long): F[Unit] = {
        Sync[F].delay {
          // Bound the time a request can hold the worker at the synchronous ZIO boundary.
          val maxSleepMillis = 100L
          val duration = Duration.fromMillis(math.max(0L, math.min(millis, maxSleepMillis)))
          Unsafe.unsafe { implicit unsafe =>
            Runtime.default.unsafe.run(
              //CWE-400
              //SINK
              Clock.sleep(duration)
            ).getOrThrowFiberFailure()
          }
        }
      }
    }
}
