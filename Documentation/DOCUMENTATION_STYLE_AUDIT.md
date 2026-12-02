# Wolfram Documentation Center style audit

## Canonical local references

The documentation source and build are benchmarked against files installed with Wolfram 15:

- `FunctionBaseTemplateExt.nb`, the canonical authoring template in `DocumentationTools/FrontEnd/TextResources`.
- `FunctionPageStylesExt.nb`, the installed symbol-page stylesheet.
- `PacletTools/Examples/Greetings/Documentation/English/ReferencePages/Symbols/SayHello.nb`, Wolfram's own complete paclet symbol-page example.

The previous MMAMixedEffects pages copied some *rendered* page decorations into the authoring notebooks. That was the core stylistic error. In particular, they began with a hand-built `AnchorBarGrid`, placed metadata at the end, used an `ObjectNameTranslation` subtitle that the template does not use, and treated every example heading as an ordinary section. Those pages could resemble a web page but were not structurally authentic DocumentationTools notebooks.

## Official authoring and build guidance

Wolfram's official [Creating Paclets](https://reference.wolfram.com/language/PacletTools/tutorial/CreatingPaclets.html) tutorial distinguishes authoring notebooks from finished in-product notebooks and requires `PacletDocumentationBuild` to perform the transformation. The official [Authoring Symbol Pages Using Documentation Tools](https://reference.wolfram.com/language/DocumentationTools/tutorial/AuthoringSymbolPagesUsingDocumentationTools.html) page specifies usage templates, Notes, option tables, example initialization, Basic Examples, delimiters, standard extended-example sections, links, and search metadata. [PacletDocumentationBuild](https://reference.wolfram.com/language/PacletTools/ref/PacletDocumentationBuild.html) is the supported build step.

## Required source structure

Each rebuilt symbol source page now follows this canonical order:

1. History metadata.
2. Categorization, keywords, and syntax-template groups.
3. `ObjectName`, multi-form `Usage`, Notes, Details, and a true `3ColumnTableMod` option table.
4. See Also, Tech Notes, Related Guides, and Related Links groups.
5. `ExamplesInitializationSection` whose cells load the package and define the page's deterministic data sets; they are evaluated during the build.
6. A `PrimaryExamplesSection` containing Basic Examples directly.
7. One tagged `ExtendedExamplesSection` with the standard Scope, Generalizations & Extensions, Options, Applications, Properties & Relations, Possible Issues, Interactive Examples, and Neat Examples subsections.
8. `CellContext -> "Global`"` and the installed `FunctionPageStylesExt.nb` stylesheet.

The build product, rather than the authoring source, supplies the system-style anchor bar, context header, navigation chrome, and open/close example controls.

## Content quality gate

- Examples live in `DocumentationExamples.wl` as held expressions. `BuildDocumentation.wls`
  evaluates every one in page order with the paclet loaded from the source tree and stores
  the output and messages it produced; no output is typed in by hand.
- The build fails on an unexpected message, a failure value, an unconverged fit, an output
  too large for a page, a documented option that does not exist or has another default, an
  undocumented option, or a documented property that a fit of the page does not provide.
- Every data set is generated deterministically by an input shown on the page, so no page
  depends on a file outside the paclet.
- `CheckDocumentationExamples.wls` re-evaluates every Input cell of the built pages in a
  fresh kernel and compares the results with the stored Output and Message cells.
- `CheckDocumentationStructure.wls` checks the canonical cell structure of each page.
- Basic examples use ordinary Wolfram expressions rather than R formula notation.
- PDF export uses the *built* in-product notebooks, not the authoring notebooks.
