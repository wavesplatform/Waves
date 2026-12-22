package com.wavesplatform.state.diffs.smart

import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.common.utils.Base58
import com.wavesplatform.db.WithDomain
import com.wavesplatform.db.WithState.AddrWithBalance
import com.wavesplatform.features.BlockchainFeatures.FinalityImprovements
import com.wavesplatform.lang.v1.compiler.TestCompiler
import com.wavesplatform.settings.TestFunctionalitySettings
import com.wavesplatform.test.PropSpec
import com.wavesplatform.transaction.{Proofs, TxHelpers}
import org.bouncycastle.crypto.generators.MLDSAKeyPairGenerator
import org.bouncycastle.crypto.params.{MLDSAKeyGenerationParameters, MLDSAParameters, MLDSAPublicKeyParameters, ParametersWithRandom}
import org.bouncycastle.crypto.signers.MLDSASigner

import java.security.SecureRandom

class MlDsaAccountVerifierTest extends PropSpec with WithDomain {
  property("account verifier checks transaction proofs with ML-DSA") {
    val random = new SecureRandom
    val generator = new MLDSAKeyPairGenerator
    generator.init(new MLDSAKeyGenerationParameters(random, MLDSAParameters.ml_dsa_44))
    val keys = generator.generateKeyPair()
    val account = TxHelpers.signer(1)
    val recipient = TxHelpers.signer(2)
    val publicKey = keys.getPublic.asInstanceOf[MLDSAPublicKeyParameters].getEncoded
    val verifier = TestCompiler(com.wavesplatform.lang.directives.values.V10).compileExpression(
      s"mlDsa44Verify(tx.bodyBytes, tx.proofs[0], base58'${Base58.encode(publicKey)}')"
    )

    val balances = AddrWithBalance.enoughBalances(account, recipient)
    withDomain(domainSettingsWithFS(TestFunctionalitySettings.withFeatures(FinalityImprovements)), balances) { d =>
      d.appendAndAssertSucceed(TxHelpers.setScript(account, verifier))

      val unsigned = TxHelpers.transfer(account, recipient.toAddress, 1)
      val signer = new MLDSASigner
      signer.init(true, new ParametersWithRandom(keys.getPrivate, random))
      val body = unsigned.bodyBytes()
      signer.update(body, 0, body.length)
      val signed = unsigned.copy(proofs = Proofs(ByteStr(signer.generateSignature())))

      d.appendAndAssertSucceed(signed)
    }
  }
}
