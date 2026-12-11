package com.wavesplatform.crypto.dcap

import cats.syntax.either.*
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.crypto.dcap.DcapJson.*

private[wavesplatform] object DstackMrConfig {
  def parse(doc: Array[Byte]): Either[String, (ByteStr, ByteStr)] =
    for {
      json <- DcapJson.parse(doc).leftMap(_ => "Invalid dstack MR config JSON")
      _    <- Either.raiseUnless(json != null && json.isObject && json.size() == 7)("Expected a dstack MR config object with seven fields")
      _    <- integer(json \ "version", "version").filterOrElse(_ == 3, "Unsupported dstack MR config version")
      _    <- text(json \ "app_id", "app_id")
      _    <- text(json \ "instance_id", "instance_id")
      _    <- text(json \ "key_provider", "key_provider")
      _ <- Either.raiseUnless((json \ "init_script_hashes").isArray && (json \ "init_script_hashes").isEmpty)(
        "Expected empty dstack init_script_hashes"
      )
      compose <- hex(json \ "compose_hash", "compose_hash").filterOrElse(_.size == 32, "Invalid dstack compose hash")
      kms     <- hex(json \ "key_provider_id", "key_provider_id").filterOrElse(_.size > 0, "Invalid dstack key provider ID")
    } yield (compose, kms)
}
