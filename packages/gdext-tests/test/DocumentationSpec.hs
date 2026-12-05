module DocumentationSpec (spec) where

import Documentation
import Test.Hspec

render :: String -> [String]
render = comment (`elem` ["Node", "int"])

spec :: Spec
spec = describe "comment" $ do
  it "says nothing for an empty description" $
    render " \n " `shouldBe` []

  it "makes a paragraph of every line" $
    render "One.\nTwo." `shouldBe` ["-- | One.", "--", "-- Two."]

  it "keeps the names of the engine in references, in monospace" $
    render "[method add_child] adds [param node] to a [Node], see [constant MODE_A]."
      `shouldBe` ["-- | @add_child@ adds @node@ to a @Node@, see @MODE_A@."]

  it "keeps as text a tag which is not known" $
    render "array[i] of [project_name]" `shouldBe` ["-- | array\\[i\\] of \\[project_name\\]"]

  it "converts emphasis, and keeps a tag without its end as text" $
    render "[b]Note:[/b] [i]all[/i] of a[i]" `shouldBe` ["-- | __Note:__ /all/ of a\\[i\\]"]

  it "escapes what Haddock would read as markup" $
    render "a/b 'c' \"D\" @e <f> #g $h __i__"
      `shouldBe` ["-- | a\\/b \\'c\\' \\\"D\\\" \\@e \\<f> \\#g \\$h \\_\\_i\\_\\_"]

  it "escapes within code, without reading tags there" $
    render "[code]a[0] / @[/code]" `shouldBe` ["-- | @a\\[0\\] \\/ \\@@"]

  it "reads a tag of code with attributes" $
    render "[code skip-lint]x[/code]" `shouldBe` ["-- | @x@"]

  it "links addresses, with those of the documentation completed" $
    render "[url=$DOCS_URL/a.html]the tutorial[/url] and [url]https://example.org[/url]"
      `shouldBe` ["-- | [the tutorial](https://docs.godotengine.org/en/stable/a.html) and <https://example.org>"]

  it "keeps the GDScript of examples as it is, and leaves out C#" $
    render "Do:\n[codeblocks]\n[gdscript]\nif a:\n\tb(\"/\")\n[/gdscript]\n[csharp]\nB();\n[/csharp]\n[/codeblocks]\nDone."
      `shouldBe` ["-- | Do:", "--", "-- > if a:", "-- >     b(\"/\")", "--", "-- Done."]

  it "keeps a single example, unless it is C#" $ do
    render "[codeblock lang=text]\n  a\n\n  b\n[/codeblock]" `shouldBe` ["-- | > a", "-- >", "-- > b"]
    render "[codeblock lang=csharp]\nB();\n[/codeblock]" `shouldBe` []

  it "keeps a line from being read as a heading or an example" $
    render "= a\n> b" `shouldBe` ["-- | \\= a", "--", "-- \\> b"]
