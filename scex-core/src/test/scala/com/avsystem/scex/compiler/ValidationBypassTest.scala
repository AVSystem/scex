package com.avsystem.scex
package compiler

import com.avsystem.commons.misc.TypeString
import com.avsystem.scex.compiler.ScexCompiler.CompilationFailedException
import com.avsystem.scex.japi.{JavaScexCompiler, XmlFriendlyJavaScexCompiler}
import com.avsystem.scex.util.{PredefinedAccessSpecs, SimpleContext}
import com.avsystem.scex.validation.SymbolValidator._
import com.avsystem.scex.validation.SyntaxValidator
import org.scalatest.funsuite.AnyFunSuite

import scala.reflect.macros.Universe

abstract class ValidationBypassTest extends AnyFunSuite with CompilationTest {

  private final val PocProperty = "scex.poc"
  private final val SetProperty = s"""java.lang.System.setProperty("$PocProperty","1")"""

  private def compile[T: TypeString](
    expr: String,
    template: Boolean,
    acl: List[MemberAccessSpec] = PredefinedAccessSpecs.basicOperations,
    variableTypes: Map[String, TypeString[_]] = Map.empty,
  ): T = {
    val ctx = SimpleContext(())
    ctx.setVariable("x", "xv")
    compiler
      .getCompiledExpression[SimpleContext[Unit], T](createProfile(acl), expr, variableTypes, template)
      .apply(ctx)
  }

  private def assertRejected(errorPrefix: String)(code: => Any): Unit = {
    System.clearProperty(PocProperty)
    val exception = intercept[CompilationFailedException](code)
    assert(exception.errors.nonEmpty)
    assert(exception.errors.forall(_.msg.startsWith(errorPrefix)), exception.getMessage)
    assert(System.getProperty(PocProperty) == null)
  }

  private def assertEscapeRejected(code: => Any): Unit =
    assertRejected("Expected a single")(code)

  protected def assertAccessForbidden(fragment: String)(code: => Any): Unit = {
    val exception = intercept[CompilationFailedException](code)
    assert(exception.errors.forall(_.msg.startsWith("Member access forbidden")), exception.getMessage)
    assert(exception.errors.exists(_.msg.contains(fragment)), exception.getMessage)
  }

  private val templateEscape = s"""a\"\"\"}))));$SetProperty;val _z=(((({\"\"\"b"""
  private val expressionEscape = s""""a"}))));$SetProperty;val _z=(((({"b""""

  test("template that closes the wrapper is rejected") {
    assertEscapeRejected(compile[String](templateEscape, template = true))
  }

  test("expression that closes the wrapper is rejected") {
    assertEscapeRejected(compile[String](expressionEscape, template = false))
  }

  test("expression that closes the wrapper is rejected with typed variables") {
    assertEscapeRejected(
      compile[String](expressionEscape, template = false, variableTypes = Map("x" -> TypeString[String]))
    )
  }

  test("expressions that close only some wrapper levels are rejected") {
    List(
      """"a"}).concat({"b"""",
      s""""a"})).concat(({$SetProperty;"b"""",
      s""""a"}))).concat((({$SetProperty;"b"""",
      """"a")""",
      """"a"}""",
      """"a".concat("b"""",
    ).foreach(expr => assertEscapeRejected(compile[String](expr, template = false)))
  }

  test("templates that close only some wrapper levels or the interpolation are rejected") {
    List(
      s"""$${"a"} b\"\"\"}))));$SetProperty;val _z=(((({\"\"\"c""",
      s"""a\"\"\"})).concat(({$SetProperty;\"\"\"b""",
      "a\"\"\"+\"\"\"b",
    ).foreach(expr => assertEscapeRejected(compile[String](expr, template = true)))
  }

  test("setter expression that closes the wrapper is rejected") {
    List(
      false -> s"""_vars.x}))));$SetProperty;val _z=(((({_vars.x""",
      true -> s"""$${_vars.x}\"\"\"}))));$SetProperty;val _z=(((({\"\"\"$${_vars.x}""",
    ).foreach { case (template, expr) =>
      assertEscapeRejected {
        compiler
          .getCompiledSetterExpression[SimpleContext[Unit], String](
            createProfile(PredefinedAccessSpecs.basicOperations),
            expr,
            template,
          )
          .apply(SimpleContext(()))
          .apply("v")
      }
    }
  }

  test("presentation compiler reports the escape") {
    val profile = createProfile(PredefinedAccessSpecs.basicOperations)
    List(true -> templateEscape, false -> expressionEscape).foreach { case (template, expr) =>
      val errors = compiler.getCompleter[SimpleContext[Unit], String](profile, template = template).getErrors(expr)
      assert(errors.nonEmpty && errors.forall(_.msg.startsWith("Expected a single")), errors)
    }
  }

  test("valid expressions and templates with brackets and quotes still compile") {
    assert(compile[String]("""_ctx.getVariable("x")""", template = false) == "xv")
    assert(compile[String]("_vars.x", template = false) == "xv")
    assert(compile[String]("\"a\" // c", template = false) == "a")
    assert(compile[String]("{ \"a\" }", template = false) == "a")
    assert(compile[String]("\"a\".concat(\"}\").concat(\")\")", template = false) == "a})")
    assert(compile[String]("a ${\"}\"} b ${\")\"} c ${_vars.x}", template = true) == "a } b ) c xv")
    assert(compile[String]("${\"\"\"x}))\"\"\"}", template = true) == "x}))")
    assert(compile[String]("a\"\"", template = true) == "a\"\"")
  }

  test("not-validated member selected from unchecked code is rejected") {
    val typedX = Map[String, TypeString[_]]("x" -> TypeString[String])
    List(
      s"""{ $SetProperty; _ctx }.getVariable("x")""" -> Map.empty[String, TypeString[_]],
      s"""(if ($SetProperty == null) _ctx else _ctx).getVariable("x")""" -> Map.empty[String, TypeString[_]],
      s"""{ $SetProperty; com.avsystem.scex.compiler.TemplateInterpolations }.safeToString("a")""" ->
        Map.empty[String, TypeString[_]],
      s"""{ $SetProperty; _ctx }.root""" -> Map.empty[String, TypeString[_]],
      s"""{ $SetProperty; _vars }.x""" -> Map.empty[String, TypeString[_]],
      s"""{ $SetProperty; _vars }.x""" -> typedX,
      s"""{ $SetProperty; _ctx }.getTypedVariable[String]("x")""" -> typedX,
    ).foreach { case (expr, variableTypes) =>
      System.clearProperty(PocProperty)
      assertAccessForbidden("java.lang.System.setProperty") {
        compile[Any](expr, template = false, variableTypes = variableTypes)
      }
      assert(System.getProperty(PocProperty) == null)
    }
  }

  test("hand-written concat checks toString of its arguments") {
    assertAccessForbidden("toString") {
      compile[String]("com.avsystem.scex.compiler.TemplateInterpolations.concat(\"\", \"\")(_ctx)", template = false)
    }
  }

  test("template with several arguments passes the presentation compiler") {
    val errors = compiler
      .getCompleter[SimpleContext[Unit], String](createProfile(PredefinedAccessSpecs.basicOperations))
      .getErrors("""a ${1} b ${"s"} c ${_ctx.getVariable("x")}""")
    assert(errors == Nil)
  }

  test("expression cannot make its own value the root adapter") {
    val acl = allow {
      on { jr: JavaRootWithGetter =>
        jr.getName
      }
    }
    List("x", "_adapted_root").foreach { param =>
      assertAccessForbidden("name") {
        compiler.getCompiledExpression[SimpleContext[JavaRootWithGetter], Any](
          createProfile(acl),
          s"($param: java.lang.annotation.RetentionPolicy @com.avsystem.scex.compiler.annotation.RootAdapter) => $param.name",
          template = false,
        )
      }
    }
  }

  test("typed variable still compiles") {
    val ctx = SimpleContext(())
    ctx.setTypedVariable("n", 42)
    val result = compiler
      .getCompiledExpression[SimpleContext[Unit], Int](
        createProfile(Nil),
        "_vars.n",
        Map("n" -> TypeString[Int]),
        template = false,
      )
      .apply(ctx)
    assert(result == 42)
  }
}

class DefaultValidationBypassTest extends ValidationBypassTest {
  test("expression cannot declare its own root adapter") {
    val acl = allow {
      on { jr: JavaRootWithGetter =>
        jr.getName
      }
    }
    val base = createProfile(acl)
    val profile = new ExpressionProfile(
      base.name,
      new SyntaxValidator {
        def validateSyntax(u: Universe)(tree: u.Tree): (Boolean, List[u.Tree]) = (true, tree.children)
      },
      base.symbolValidator,
      base.symbolAttributes,
      base.expressionHeader,
      base.expressionUtils,
      base.dynamicVariablesEnabled,
    )
    assertAccessForbidden("name") {
      compiler.getCompiledExpression[SimpleContext[JavaRootWithGetter], Any](
        profile,
        "{ val _adapted_root: java.lang.annotation.RetentionPolicy @com.avsystem.scex.compiler.annotation.RootAdapter = _vars.rp; _adapted_root.name }",
        Map("rp" -> TypeString[java.lang.annotation.RetentionPolicy]),
        template = false,
      )
    }
  }
}

class XmlFriendlyValidationBypassTest extends ValidationBypassTest {
  override protected def createCompiler: JavaScexCompiler = new XmlFriendlyJavaScexCompiler(new ScexSettings)
}
