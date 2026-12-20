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
          val mediaDirectory = Paths.get("media").toAbsolutePath.normalize()
          val requestedPath = path.toAbsolutePath
          if (!requestedPath.normalize().startsWith(mediaDirectory)) {
            throw new java.io.IOException("Invalid profile image path")
          }

          val mediaRoot = mediaDirectory.toRealPath()
          val imagePath = requestedPath.toRealPath()
          if (imagePath == mediaRoot || !imagePath.startsWith(mediaRoot)) {
            throw new java.io.IOException("Invalid profile image path")
          }
          Files.readAllBytes(imagePath)
        }
      }

      override def sleep(millis: Long): F[Unit] = {
        Sync[F].delay {
          // Bound the time a request can keep the synchronous runtime bridge waiting.
          val maxSleepMillis = 100L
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
