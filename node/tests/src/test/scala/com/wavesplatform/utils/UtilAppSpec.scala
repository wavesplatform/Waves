package com.wavesplatform.utils

import com.wavesplatform.account.KeyPair
import com.wavesplatform.common.utils.Base58
import com.wavesplatform.db.WithDomain
import com.wavesplatform.state.Height
import com.wavesplatform.test.*
import org.bouncycastle.crypto.params.{MLDSAParameters, MLDSAPublicKeyParameters}
import org.bouncycastle.crypto.signers.MLDSASigner
import org.bouncycastle.util.encoders.Hex
import play.api.libs.json.{JsObject, Json}

import java.nio.charset.StandardCharsets
import java.nio.file.Files

class UtilAppSpec extends FreeSpec with WithDomain {
  private val withStateHashes = DomainPresets.RideV6

  private def json(result: Either[String, Array[Byte]]): JsObject = Json.parse(result.value).as[JsObject]

  "create-keys derives the address for the configured network" in {
    val config = Files.createTempFile("create-keys", ".conf")
    try {
      Files.writeString(config, "waves.blockchain.type = stagenet")
      val cmd  = UtilApp.Command(configFile = Some(config.toString))
      val seed = "3KMf"
      val keys = json(UtilApp.Actions.doCreateKeyPair(cmd, seed.getBytes(StandardCharsets.UTF_8)))

      (keys \ "address").as[String] shouldBe KeyPair.fromSeed(seed).value.toAddress('S'.toByte).toString
    } finally Files.deleteIfExists(config)
  }

  "ML-DSA signing" - {
    Seq(
      44 -> (MLDSAParameters.ml_dsa_44, 2420),
      65 -> (MLDSAParameters.ml_dsa_65, 3309),
      87 -> (MLDSAParameters.ml_dsa_87, 4627)
    ).foreach { case (level, (parameters, signatureSize)) =>
      s"creates keys and signs input with ML-DSA-$level" in {
        val keyPair = json(UtilApp.Actions.doCreateMlDsaKeyPair(level))
        (keyPair \ "algorithm").as[String] shouldBe s"ML-DSA-$level"
        val privateKeySeed = Base58.decode((keyPair \ "privateKeySeed").as[String])
        val publicKeyBytes = Base58.decode((keyPair \ "publicKey").as[String])
        val message = "RIDE ML-DSA".getBytes(StandardCharsets.UTF_8)
        val signature = UtilApp.Actions.doSignMlDsa(level, privateKeySeed, message).value

        signature.length shouldBe signatureSize
        val verifier = new MLDSASigner
        verifier.init(false, new MLDSAPublicKeyParameters(parameters, publicKeyBytes))
        verifier.update(message, 0, message.length)
        verifier.verifySignature(signature) shouldBe true
      }
    }

    "rejects unsupported levels and invalid private key seeds" in {
      UtilApp.Actions.doCreateMlDsaKeyPair(99) shouldBe Left("Invalid ML-DSA level: 99. Expected 44, 65, or 87")
      UtilApp.Actions.doSignMlDsa(44, Array.emptyByteArray, Array.emptyByteArray) shouldBe Left("ML-DSA private key seed must be exactly 32 bytes")
    }
  }

  "state-hash" - {
    "shows the debug API state hash at the given height" in withDomain(withStateHashes) { d =>
      (1 to 3).foreach(_ => d.appendBlock())

      val result = json(UtilApp.Actions.doStateHash(d.rocksDBWriter, Some(Height(2))))

      (result \ "height").as[Int] shouldBe 2
      (result \ "blockId").as[String] shouldBe d.rocksDBWriter.blockHeader(2).value.id().toString
      (result \ "stateHash").as[String] shouldBe Hex.toHexString(d.rocksDBWriter.loadStateHash(Height(2)).value.totalHash.arr)
    }

    "shows the state hash at the top persisted height when no height is given" in withDomain(withStateHashes) { d =>
      (1 to 3).foreach(_ => d.appendBlock())

      val result = json(UtilApp.Actions.doStateHash(d.rocksDBWriter, None))

      (result \ "height").as[Int] shouldBe d.rocksDBWriter.height
    }
  }

  "rollback-to" - {
    "rolls the persisted state back to the given height" in withDomain(DomainPresets.RideV6) { d =>
      (1 to 5).foreach(_ => d.appendBlock())

      UtilApp.Actions.doRollbackTo(d.rocksDBWriter, Height(2)).map(new String(_)) shouldBe Right("Rolled back to height 2\n")
      d.rocksDBWriter.height shouldBe 2
    }

    "refuses a height that is not below the persisted height" in withDomain(DomainPresets.RideV6) { d =>
      (1 to 5).foreach(_ => d.appendBlock())
      val height = d.rocksDBWriter.height

      UtilApp.Actions.doRollbackTo(d.rocksDBWriter, Height(height + 10)) shouldBe Left(s"Height ${height + 10} is not below the current height $height")
      UtilApp.Actions.doRollbackTo(d.rocksDBWriter, Height(height)) shouldBe Left(s"Height $height is not below the current height $height")
      d.rocksDBWriter.height shouldBe height
    }

    "refuses to roll back below the safe rollback height" in withDomain(
      DomainPresets.RideV6.copy(dbSettings = DomainPresets.RideV6.dbSettings.copy(maxRollbackDepth = 2))
    ) { d =>
      (1 to 6).foreach(_ => d.appendBlock())

      UtilApp.Actions.doRollbackTo(d.rocksDBWriter, Height(1)) shouldBe Left("Rollback is possible only to the block at the height: 3")
      d.rocksDBWriter.height shouldBe 5
    }
  }
}
