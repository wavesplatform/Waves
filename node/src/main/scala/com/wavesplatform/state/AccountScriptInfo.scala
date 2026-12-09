package com.wavesplatform.state

import com.wavesplatform.account.PublicKey
import com.wavesplatform.lang.script.Script
import org.github.jamm.MemoryMeter

case class AccountScriptInfo(
    publicKey: PublicKey,
    script: Script,
    verifierComplexity: Long,
    complexitiesByEstimator: Map[Int, Map[String, Long]] = Map.empty
) {
  lazy val memSize: Int = AccountScriptInfo.memMeter.measureDeep(this).toInt
}

object AccountScriptInfo {
  private[AccountScriptInfo] val memMeter = MemoryMeter.builder().build()  
}
