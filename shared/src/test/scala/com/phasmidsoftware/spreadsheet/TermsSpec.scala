/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.Terms
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import zio.json.*

class TermsSpec extends AnyFlatSpec with Matchers {

  behavior of "Terms.summary"

  it should "end with … when there are more terms" in {
    Terms(List("2", "3", "5"), more = true).summary(2) shouldBe "2, 3, …"
    Terms(List("2", "3", "5"), more = true).summary(3) shouldBe "2, 3, 5, …"
  }

  it should "end with … when it leaves out terms it has" in {
    Terms(List("3", "22/7"), more = false).summary(1) shouldBe "3, …"
  }

  it should "end without … when it shows all of a finite sequence" in {
    Terms(List("3", "22/7"), more = false).summary(2) shouldBe "3, 22/7"
  }

  behavior of "Terms JSON"

  it should "go there and back" in {
    val terms = Terms(List("1", "3/2"), more = true)
    terms.toJson.fromJson[Terms] shouldBe Right(terms)
  }
}
