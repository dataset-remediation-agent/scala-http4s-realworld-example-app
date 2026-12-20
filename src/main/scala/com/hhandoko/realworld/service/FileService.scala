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
          val mediaRoot = Paths.get("media").toAbsolutePath.normalize()
          val requestedPath = path.toAbsolutePath
          if (!requestedPath.normalize().startsWith(mediaRoot)) {
            throw new java.io.IOException("Image path is outside the media directory")
          }

          val realRoot = mediaRoot.toRealPath()
          val realPath = requestedPath.toRealPath()
          if (realPath == realRoot || !realPath.startsWith(realRoot)) {
            throw new java.io.IOException("Image path is outside the media directory")
          }
          Files.readAllBytes(realPath)
        }
      }

      override def sleep(millis: Long): F[Unit] = {
        Sync[F].delay {
          val maxSleepMillis = 1000L
          val duration = Duration.fromMillis(math.min(math.max(millis, 0L), maxSleepMillis))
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
