package smithyu

import cats.effect.IO
import cats.effect.Resource
import software.amazon.smithy.build.MockManifest
import software.amazon.smithy.build.PluginContext
import software.amazon.smithy.model.loader.ModelAssembler
import software.amazon.smithy.model.node.ObjectNode
import weaver.IOSuite

import java.nio.file.Files
import java.nio.file.Path
import scala.sys.process.*
import software.amazon.smithy.model.node.ArrayNode
import software.amazon.smithy.model.node.Node
import java.nio.file.Paths
import scala.reflect.io.File
import weaver.TestName
import software.amazon.smithy.model.shapes.ShapeId
import scala.jdk.CollectionConverters.*
import smithyu.codegen.render
import concurrent.duration.*
import weaver.SimpleIOSuite

object CodegenTest extends SimpleIOSuite {

  ucmTest("Negative ints regression test")(
    """|intEnum MyIntEnum {
       |  NEGATIVE = -1
       |  POSITIVE = 1
       |  ZERO = 0
       |}
       |""".stripMargin
  )

  ucmTest("Keywords")(
    """|structure Keywords {
       |  type: String
       |  do: String
       |  unique: String
       |}
       |""".stripMargin
  )

  ucmTest("Simple shapes can be compiled")(
    """|structure Person {
       |  @required
       |  name: String
       |  age: Integer
       |}
       |
       |enum Status {
       |  ACTIVE
       |  INACTIVE
       |}
       |""".stripMargin
  )

  ucmTest("Self-recursive struct can be compiled")(
    """|structure RecursiveStruct {
       |  a: String
       |  b: RecursiveStruct
       |}
       |""".stripMargin
  )

  ucmTest("Self-recursive union can be compiled")(
    """|union RecursiveUnion {
       |  a: String
       |  b: RecursiveUnion
       |}
       |""".stripMargin
  )

  ucmTest("Mutually-recursive union can be compiled")(
    """|union RecFirst {
       |  end: Unit
       |  rec: RecSecond
       |}
       |
       |union RecSecond {
       |  end: Unit
       |  rec: RecFirst
       |}
       |""".stripMargin
  )

  ucmTest("Double-mutually-recursive union can be compiled")(
    """|union RecFirst {
       |  end: Unit
       |  self: RecFirst
       |  rec: RecSecond
       |}
       |
       |union RecSecond {
       |  end: Unit
       |  self: RecSecond
       |  rec: RecFirst
       |}
       |""".stripMargin
  )

  ucmTest("Mutually-recursive union triangle can be compiled".only)(
    """|union RecFirst {
       |  end: Unit
       |  rec: RecSecond
       |  rec2: RecLast
       |}
       |
       |union RecSecond {
       |  end: Unit
       |  rec: RecFirst
       |  rec2: RecLast
       |}
       |
       |union RecLast {
       |  end: Unit
       |  rec: RecFirst
       |  rec2: RecSecond
       |  self: RecLast
       |  again: RecFirst
       |  selfAgain: RecLast
       |}
       |""".stripMargin
  )

  case class TestContext(discoveredShapes: List[ShapeId])

  val ctx: TestContext ?=> TestContext = summon

  def compileAllCodecs(using TestContext) =
    s"""|compileCodecs = do
        |  ${ctx.discoveredShapes
         .map(t =>
           s"compileFull jsonWriterCompiler ${t.render}.schema |> ignore"
         )
         .mkString("\n  ")}
        |""".stripMargin

  def pluginSettings(namespaces: List[String]): ObjectNode =
    Node.objectNodeBuilder
      .withMember("namespaces", Node.fromStrings(namespaces*))
      .build()

  def ucmTest(
      name: TestName
  )(
      modelText: String,
      extraCommands: List[String] = Nil,
      extraCode: TestContext ?=> String = "",
      header: String = defaultHeader
  ): Unit = test(name) {
    IO.defer {
      // Build the model
      val model = new ModelAssembler()
        .addUnparsedModel("test.smithy", header + modelText)
        .assemble()
        .unwrap()

      // Run the plugin with a MockManifest
      val manifest = new MockManifest()
      val context  = PluginContext
        .builder()
        .model(model)
        .fileManifest(manifest)
        .settings(pluginSettings(List("test")))
        .build()

      new Plugin().execute(context)

      // Read generated Unison code
      val generatedCode = manifest.expectFileString("generated.u")

      given TestContext = TestContext(
        discoveredShapes = model
          .getShapeIds()
          .asScala
          .toList
          .filter(_.getNamespace == "test")
          .filterNot(_.hasMember())
      )

      // Write UCM transcript that loads and typechecks the generated code
      val transcriptContent =
        s"""@# Codegen test
            @
            @```unison
            @$generatedCode
            @$compileAllCodecs
            @```
            @
            @```ucm
            @${List
             .concat(List("add", "run compileCodecs"), extraCommands)
             .map(c => s"scratch/main> $c")
             .mkString("\n")}
            @```
            @""".stripMargin('@')

      val transcriptFile =
        os.temp(prefix = "smithy-unison-test-transcript-", suffix = ".md")

      os.write.over(transcriptFile, transcriptContent)

      val codebasePath =
        tempCodebase(os.pwd / "src/test/resources/codebase")

      os.write.over(os.pwd / "scratch.u", generatedCode)

      IO.interruptibleMany {
        os.proc(
          "ucm",
          "transcript.fork",
          "--codebase",
          codebasePath.toString(),
          transcriptFile.toString
        ).call()
      }.timeout(10.seconds)
    }.map { result =>
      expect.same(0, result.exitCode)
    }
  }

  // Workaround for transcript.fork requiring a lock
  def tempCodebase(from: os.Path): os.Path = {
    val to = os.temp.dir(prefix = "smithy-unison-test-codebase-")

    os.copy.over(
      from,
      to
    )

    to
  }

  def defaultHeader =
    """$version: "2"
      |
      |namespace test
      |
      |""".stripMargin
}
