import VersoSlides
import Chapter2

open VersoSlides

def main : IO UInt32 := do
  let css ← IO.FS.readFile "custom.css"
  slidesMain
    (config := {
      theme := "white"
      slideNumber := true
      margin := 0.02
      outputDir := "../2/verso_slides"
      mathPrelude := "\\def\\BP{\\mathbf{P}}\n\\def\\BE{\\mathbf{E}}\n\\def\\BI{\\mathbf{1}}\n\\def\\BV{\\mathrm{Var}}\n"
      extraCss := #[{ filename := "custom.css", contents := ⟨css⟩ }]
    })
    (doc := %doc Chapter2)
