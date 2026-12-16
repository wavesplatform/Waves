package com.wavesplatform.common

import com.wavesplatform.account.Address
import com.wavesplatform.crypto
import com.wavesplatform.transaction.TxValidationError.InvalidAddress
import org.openjdk.jmh.annotations.*

import java.nio.file.{Files, Path}
import java.util.Arrays
import java.util.concurrent.TimeUnit
import scala.compiletime.uninitialized
import scala.util.Random

@State(Scope.Thread)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@BenchmarkMode(Array(Mode.AverageTime))
@Threads(1)
@Fork(3)
@Warmup(iterations = 4, time = 2)
@Measurement(iterations = 5, time = 2)
class AddressFromBytesBenchmark {
  @Param(Array("1024", "100000", "400000"))
  var workload: String = uninitialized

  private val chainId                       = 'W'.toByte
  private val expectedChainId               = Some(chainId)
  private val payloadLength                 = Address.AddressLength - Address.ChecksumLength
  private var addresses: Array[Array[Byte]] = uninitialized
  private var payloads: Array[Array[Byte]]  = uninitialized
  private var index                         = 0

  @Setup
  def setup(): Unit = {
    addresses = workload.toIntOption match {
      case Some(workingSet) =>
        require(workingSet > 0, "The working set must be positive")
        val random = new Random(0L)
        Array.fill(workingSet) {
          val payload = new Array[Byte](payloadLength)
          random.nextBytes(payload)
          payload(0) = Address.AddressVersion
          payload(1) = chainId
          payload ++ Address.calcCheckSum(payload)
        }
      case None =>
        val trace = Files.readAllBytes(Path.of(workload))
        require(trace.nonEmpty && trace.length % Address.AddressLength == 0, "Expected a trace of 26-byte mainnet address records")
        trace.grouped(Address.AddressLength).toArray
    }
    payloads = addresses.map(address => Arrays.copyOf(address, payloadLength))
    require(Address.validateBytes(addresses(0), expectedChainId).exists(address => Arrays.equals(address.bytes, addresses(0))))
  }

  private def next(batch: Array[Array[Byte]]): Array[Byte] = {
    val bytes = batch(index)
    index += 1
    if (index == batch.length) index = 0
    bytes
  }

  @Benchmark
  def cached(): Either[InvalidAddress, Address] =
    Address.fromBytes(next(addresses), expectedChainId)

  @Benchmark
  def uncached(): Either[InvalidAddress, Address] =
    Address.validateBytes(next(addresses), expectedChainId)

  @Benchmark
  def checksumHash(): Array[Byte] =
    crypto.secureHash(next(payloads))
}
