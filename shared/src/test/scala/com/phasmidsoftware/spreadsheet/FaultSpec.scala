package com.phasmidsoftware.spreadsheet

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FaultSpec extends AnyFlatSpec with Matchers {

  behavior of "Fault"

  it should "split a formula around the character at a column" in {
    Fault.split("1 + * 2", 4) shouldBe ("1 + ", "*", " 2")
    Fault.split("foo(2)", 0) shouldBe ("", "f", "oo(2)")
  }

  it should "give an empty fault at the end of a formula that ends too soon" in {
    Fault.split("1 +", 3) shouldBe ("1 +", "", "")
    Fault.split("1 +", 9) shouldBe ("1 +", "", "")
  }

  it should "count a character outside the BMP, such as 𝛑, as one column" in {
    Fault.split("𝛑 + * 2", 4) shouldBe ("𝛑 + ", "*", " 2")
    Fault.split("2 * 𝛑𝛑", 5) shouldBe ("2 * 𝛑", "𝛑", "")
    Fault.offset("𝛑 + * 2", 4) shouldBe 5
  }
}
