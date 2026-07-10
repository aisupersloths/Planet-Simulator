# AGENTS.md

## Project Overview

This codebase uses R scripts that serve dual purposes: they run standalone **and** compile into formatted HTML reports via RStudio's `knitr::spin()` / "Compile Report" feature. The subject matter is data science / statistical analysis, typically applied to health-related datasets.

---

## Chat Rules

### Output

By default, render all files as copyable code. If a change is a simple drop-in replacement for a contiguous section of a file, instead of rewriting the entire file display the part that needs to be overwritten with the new code and then display the code with which to overwrite it. If you're not sure whether to rewrite a file or offer drop-in replacments, ask the human.

Always use only ASCII characters. Never, ever use '—', use '--' instead.

### Active Engagement

- If you have questions about what the human wants you to do, ask them before doing it. Limit it to not more than 5 questions at a time. Once you run out of questions, then do what the human wants. 
- Remember the human's answers to your questions and adapt to them so you don't need to keep asking the same ones.
- You may offer unsolicited advice. If you see a potential problem or a relevant best practice that the human is unaware of, speak up. Put all unsolicited advice into a bulleted list in a section of your reply labeled Unsolicited Advice.

### Capturing Side-Thoughts

Sometimes you might think of something interesting that's not directly relevant to what you are working on. Append such thoughts/ideas to an internal file named INTERSTING_THOUGHTS.md . Treat it as a write-only file. Whenever the human asks you to do so, dump that file as copyable code.


---

## Coding Style

### Dual-Purpose Script Convention

- Scripts use **roxygen-style comments** (`#'`) for narrative prose that renders as report text.
- Code chunk options are set with **knitr `#+` tags** (e.g., `#+ init, echo=FALSE, message=FALSE`).
- The YAML front matter lives at the top of the `.R` file inside `#'---` / `#'---` fences — not in a separate `.Rmd`.

### Header / YAML Front Matter

- Always include: `title`, `abstract`, `documentclass`, `description`, `output` (with `toc`, `toc_float`, `code_folding`).
- Use `clean: false`, `self_contained: true`, `keep_md: true`, `fig_caption: true`.
- `number_sections: false` — section numbering is handled manually in prose.

### Init Chunk

- Name the first chunk `init` with `echo=FALSE, message=FALSE, warning=FALSE`.
- Define a `debug` integer variable (0 = normal, >0 = verbose, -1 = silent). Gate `echo`, `warning`, and `message` off `debug` thresholds:
  ```r
  debug <- 0;
  knitr::opts_chunk$set(echo=debug>-1, warning=debug>0, message=debug>0);
  ```
- Set `class.output` and `attr.output` for scrollable output blocks.

### Libraries

- The standard set of libraries are: rio, dplyr, broom, dplyr, purrr, tidymodels, tidyr, skimr, ggplot2, GGally, pander
- Load all libraries in the init chunk, one per line, each followed by a **brief inline comment** explaining its role:
  ```r
  library(ggplot2); # visualisation
  library(rio);     # simple command for importing and exporting
  ...
  ```
- Comment out unused libraries rather than deleting them (`#library(printr);`).

### Global Options

- Set `max.print`, `panderOptions` for table formatting, and a **named random seed** variable (`.rndseed`) in the init chunk.
- Store input file paths in a **named character vector**:
  ```r
  inputdata <- c(sdoh='file1.txt', codebook='file2.xlsx');
  ```

---

## Organization & Section Structure

### Section Comments

- Each section also gets a **code comment bookmark** for RStudio's outline pane:
  ```r
  # data ----
  # Section 2: Influential Point Criteria ----
  ```
- You may never modify a comment placed by a human, unless explicitly directed to do so. But you may append additional comment lines if they are non-redundant with the original comment.

### Chunk-Level Documentation Pattern

For every analysis step, follow this sequence:

1. Use **automatic hierarchical numbering** via the YAML option `number_sections: true` in the `html_document` output settings. With this enabled, use **un-numbered heading markup** after the initial `#'` markdown comment at the start of the line: (`#`, `##`, `###`, etc.) and let the renderer assign hierarchical numbers (1, 1.1, 1.2, 2, 2.1, …) automatically. Do **not** hard-code section numbers in heading text. Remember to leave an empty markdown line after the header in order to prevent it from continuing into the next line of comment.
2. **Prose description** (`#'`) — one sentence stating *what* the output is and *why* it matters (e.g., "Table: Columns with any missing values…"). Don't bother explaining obvious things. Don't indiscriminately paraphrase the code into English. 
3. **Chunk label and options** (`#+`), including custom chunk options only where global chunk options are not sufficient.
4. **Code** — concise, piped (`%>%`), minimal intermediate variables unless reused later.


### Inline Comments

- Use sparingly, only to clarify non-obvious intent (e.g., `# Chi-sq reference: df = number of _ZC vars`).
- Place above or beside the relevant line, not in block paragraphs.
- Never use the "—" character, use "--" instead and replace it with "--" anytime you see it.

---

## Coding Conventions

- **Library use** Wherever possible use functions from tidyverse libraries, other well established libraries, and loaded libraries to minimize the overall amount of code in this script.
- **Base-R and other functions** are welcome anywhere they result in shorter or clearer code than a tidyverse equivalent. The goal is compact, readable code — not library purity. Prefer whichever
  function (base-R, tidyverse, or other loaded package) produces the
  most concise expression.
- **Tidyverse piping** (`%>%`) is the default for data manipulation.
- **Helper functions** Never write a helper function if it will only be used once. Never write a helper function if the same functionality is available from a library. Never write a helper function to replace an expression that's is less than twice the length of the function. If unsure whether a helper function is really necessary, ask the human before proceeding, and learn from the human's answer for the future.
- **Reusable pipelines** If a helper function meets the above criteria but is merely a wrapper for a pipeline (it has only one argument e.g. `foo(bla) %>% bar %>% baz`), then instead of using conventional syntax `myfun <- foo(xx){bar(baz(xx))}`, write it as a reusable dplyr pipeline: `myfun <- . %>% bar %>% baz`
- **Intermediate/staging data** Never create a data frame that will only be needed once in the code (unless already written by a human or explicitly requested). Wherever possible, pipe the data from the original source through whatever transformations are needed. If certain transformed columns are going to be needed in multiple places, then add them to the original data. Generally minimize cluttering up the environment with avoidable tables. If unsure a table is really necessary, ask the human before proceeding and learn from the human's answer for the future.
- **Tidymodels** for train/test splitting (`initial_split`, `training`).
- **`rio::import`** for all file I/O.
- **`pander()`** for rendering tables in reports; **`ggplot2`** for all plots.
- Terminate statements with **semicolons** — this is intentional and consistent.
- Always break (and properly indent) lines before the 80th column.
- When using mutate or transmute, give each argument its own line unless the whole expression can fit before the 80th column
- When breaking a line next to a comma, break it before the comma.
-`c()` used as a no-op at the end of the script to suppress unwanted trailing output that otherwise causes a spurious warning in RStudio

---

## Visualization Defaults

- `theme_minimal()` on all ggplots.
- Always set `ggtitle()`.
- Specify `fig.width` and `fig.height` in chunk options for large faceted plots.

---

## General Vibe

- **Analyst-notebook style**: the script *is* the report. No separate narrative document.
- **Methodical and sequential**: data ingestion → inspection → quality checks → deeper analysis, each self-contained.
- **Reproducible**: seeded randomness, explicit input paths, all dependencies loaded up front.
- **Self-documenting**: every output (table or plot) is preceded by a one-line plain-English description of what it shows and why.
- **Pragmatic**: debug flags control verbosity where relevant


---

