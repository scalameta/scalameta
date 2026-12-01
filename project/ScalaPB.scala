package org.scalameta
package build

import sbt.Keys._
import sbt._

/** How the build runs ScalaPB on the SemanticDB schema. */
object ScalaPB {

  /**
   * Returns a ScalaPB version whose runtime works with Scala `ver`. SIP-51 forbids a runtime that
   * needs a newer scala-library than a 2.13 `ver`.
   */
  def getScalapbVersion(ver: String) = VersionNumber(ver).numbers match {
    case Seq(2, 13, patch, _*) if patch < 16 => "0.11.17"
    case Seq(2, 13, patch, _*) if patch < 18 => "0.11.20"
    case _ => "0.11.21"
  }

  def scalapbVersion = Def.setting(getScalapbVersion(scalaVersion.value))

  def scalapbTarget(version: Def.Initialize[String], outputPath: Def.Initialize[File]) = Def.setting {
    /* sbt-protoc loads the generator in a classloader of its own, so the meta-build needs no
     * scalapb compilerplugin, whose Scala 3 build wants another protoc-bridge than sbt-protoc */
    val artifact = protocbridge
      .Artifact("com.thesamet.scalapb", "compilerplugin_2.13", version.value)
    protocbridge.Target(
      generator = protocbridge.SandboxedJvmGenerator
        .forModule("scala", artifact, "scalapb.ScalaPbCodeGenerator$", Nil),
      outputPath = outputPath.value,
      options = Seq("flat_package"), // what scalapb.gen(flatPackage = true) passes to protoc
    )
  }

  val SemanticdbProtoDir = file("semanticdb/semanticdb/shared/src/main/proto")

}
