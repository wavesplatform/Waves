import com.fasterxml.jackson.databind.ObjectMapper
import com.fasterxml.jackson.module.scala.{ClassTagExtensions, DefaultScalaModule}
import org.hjson.JsonValue
import sbt.Keys.{baseDirectory, sourceManaged, target}
import sbt.{Def, IO, *}

import java.io.File
import complete.DefaultParsers.*

object Tasks {
  val mapper = new ObjectMapper() with ClassTagExtensions
  mapper.registerModule(DefaultScalaModule)

  // V10 extends V9 documentation.
  private def inheritedDocVersion(version: Int): Int = if (version == 10) 9 else version

  private def docVersions(version: Int): Seq[Int] = Seq(inheritedDocVersion(version), version).distinct

  private def readFunctionData(baseLangDir: String, version: Int): Seq[(FuncSourceData, String)] = {
    for {
      sourceVersion <- docVersions(version)
      path          <- IO.listFiles(new File(s"$baseLangDir/doc/v$sourceVersion/funcs")).toSeq
      json = JsonValue.readHjson(IO.read(path)).asObject().toString
      func <- mapper.readValue[Map[String, List[FuncSourceData]]](json).head._2
    } yield (func, path.getName.split('.').head)
  }

  lazy val listComplexFunctions = Def.inputTask {
    val version = (' ' ~> NatBasic).parsed
    val baseLangDir = baseDirectory.value.getParentFile.getAbsolutePath

    val complexFuncs = for {
      (func, _) <- readFunctionData(baseLangDir, version)
      if func.complexity > 1
    } yield s"${func.name};${func.complexity};${func.params.mkString(",")}"


    val targetFile = ((Compile / target).value / s"complex-functions-v$version.csv")
    IO.write(targetFile, complexFuncs.mkString("\n").getBytes("utf-8"))
    targetFile
  }

  lazy val docSource = Def.task {
    val baseLangDir = baseDirectory.value.getParentFile.getAbsolutePath

    def toMapChecked[K, V](data: Seq[V], key: V => K): Map[K, V] =
      data.distinct
        .groupBy(key)
        .ensuring(
          _.forall { case (_, v) =>
            if (v.size == 1) true
            else {
              println(v)
              false
            }
          },
          "Duplicate detected"
        )
        .view
        .mapValues(_.head)
        .toMap

    def str(s: String): String = "\"" + s + "\""

    def tupleStr(l: Seq[String]): String = l.mkString("(", ", ", ")")

    def listStr(l: Seq[String]): String = "List" + tupleStr(l)

    def mapStr(kv: Map[Seq[String], Seq[String]]): String = {
      val inner = kv
        .map { case (k, v) => Seq(tupleStr(k), tupleStr(v)) }
        .map(tupleStr)
      "Map" + tupleStr(inner.toSeq)
    }

    def sumMapStr(m1: String, m2: String): String = s"$m1 ++ $m2"

    def kvStr[K, V](
        seq: Seq[V],
        key: V => K,
        keyStr: V => Seq[String],
        valueStr: V => Seq[String]
    ): String =
      mapStr(
        toMapChecked(seq, key).map { case (_, v) => (keyStr(v), valueStr(v)) }
      )

    def buildVarsStr(vars: Seq[VarSourceData], version: Int): String =
      kvStr[String, VarSourceData](
        vars,
        _.name,
        v => Seq(str(v.name), version.toString),
        v => Seq(str(v.doc))
      )

    def buildFuncsStr(funcs: Seq[FuncSourceData], version: Int): String =
      kvStr[(String, List[String]), FuncSourceData](
        funcs,
        f => (f.name, f.params),
        f => Seq(str(f.name), listStr(f.params.map(str)), version.toString),
        f => Seq(str(f.doc), listStr(f.paramsDoc.map(str)), f.complexity.toString)
      )

    def buildTypesStr(vars: Seq[TypeSourceData], ver: String): String =
      kvStr[String, TypeSourceData](
        vars,
        _.name,
        v => Seq(str(v.name), ver),
        v => Seq(listStr(v.fields.map(f => tupleStr(Seq(str(f.name), str(f.`type`))))))
      )

    def readV1V2Data(): (String, String) =
      Seq(1, 2)
        .map { version =>
          val DocSourceData(vars, funcs) = mapper.readValue[DocSourceData](new File(s"$baseLangDir/doc/v$version/data.json"))
          val varDataStr                 = buildVarsStr(vars, version)
          val funcDataStr                = buildFuncsStr(funcs, version)
          (varDataStr, funcDataStr)
        }
        .reduce { (a, b) =>
          val (v1, f1) = a
          val (v2, f2) = b
          (
            sumMapStr(v1, v2),
            sumMapStr(f1, f2)
          )
        }

    def buildCategorizedFuncsStr(funcs: Seq[(FuncSourceData, String)], version: Int): String =
      kvStr[(String, List[String]), (FuncSourceData, String)](
        funcs,
        f => (f._1.name, f._1.params),
        f => Seq(str(f._1.name), listStr(f._1.params.map(str)), version.toString),
        f =>
          Seq(
            str(f._1.doc.replace("\n", "\\n")),
            listStr(f._1.paramsDoc.map(str).map(_.replace("\n", "\\n"))),
            str(f._2),
            f._1.complexity.toString
          )
      )

    def readFuncs(version: Int): String =
      buildCategorizedFuncsStr(readFunctionData(baseLangDir, version), version)

    def readVars(version: Int): String = {
      val vars = mapper.readValue[Map[String, List[VarSourceData]]](new File(s"$baseLangDir/doc/v${inheritedDocVersion(version)}/vars.json")).head._2
      buildVarsStr(vars, version)
    }

    def readTypeData(version: Int): String = {
      val types = for {
        sourceVersion <- docVersions(version)
        path = new File(s"$baseLangDir/doc/v$sourceVersion/types.hjson")
        if sourceVersion == inheritedDocVersion(version) || path.isFile
        json = JsonValue.readHjson(IO.read(path)).asObject().toString
        entry <- mapper.readValue[Map[String, List[TypeSourceData]]](json).head._2
      } yield entry
      buildTypesStr(types, version.toString)
    }

    val docFolderR = "^v(\\d+)$".r
    val currentRideVersion =
      new File(s"$baseLangDir/doc")
        .listFiles()
        .map(_.name)
        .collect { case docFolderR(version) => version.toInt }
        .max

    val (v1V2Vars, v1V2Funcs) = readV1V2Data()
    val fromV3FuncDefs        = (3 to currentRideVersion).map(v => s"lazy val funcsV$v = ${readFuncs(v)}").mkString("\n")
    val fromV3VarDefs         = (3 to currentRideVersion).map(v => s"lazy val varsV$v = ${readVars(v)}").mkString("\n")
    val fromV3Vars            = (3 to currentRideVersion).map(v => s"varsV$v").mkString(" ++ ")
    val fromV3Funcs           = (3 to currentRideVersion).map(v => s"funcsV$v").mkString(" ++ ")
    val types                 = (1 to currentRideVersion).map(readTypeData).mkString(" ++ ")

    val sourceStr =
      s"""
         | package com.wavesplatform
         |
         | object DocSource {
         |   private val regex = "\\\\[(.+?)\\\\]\\\\(.+?\\\\)".r
         |
         |   $fromV3FuncDefs
         |   $fromV3VarDefs
         |
         |   lazy val typeData = $types
         |   lazy val varData  = $v1V2Vars ++ $fromV3Vars
         |   lazy val funcData = $v1V2Funcs ++ ($fromV3Funcs).view.mapValues(v => (regex.replaceAllIn(v._1, _.group(1)), v._2, v._4))
         | }
      """.stripMargin

    val rawDocFile = (Compile / sourceManaged).value / "com" / "wavesplatform" / "DocSource.scala"

    IO.write(rawDocFile, sourceStr)
    Seq(rawDocFile)
  }
}
