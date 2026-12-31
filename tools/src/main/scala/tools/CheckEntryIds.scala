package it.grypho.scala.leonardo
package tools

import java.nio.file.{Path, Paths}

/** Refuses an entry ID (a letter of `F`, `D`, `R`, `L`, an underscore and four digits) in the pages a reader
 *  reads (D_0541).
 *
 *  The IDs name entries in `ToDo.md` and `Done.md`, which are local and gitignored, so a reader who meets one
 *  in a published page can follow it nowhere.  METHODOLOGY-WRITING §16.2 rule 10 says it plainly: published
 *  documentation carries no entry IDs and no history of how a decision was reached.  The pages already held
 *  thirty of them when the rule was approved, written one at a time by authors who each meant to help: a
 *  condition that decays silently, which is what every guard here exists for.
 *
 *  **Scope:** the site's pages under `docs/src`, the README and the CHANGELOG.  The rule exempts a document
 *  written for maintainers, on request: [[Exempt]] lists the Markdown ones (D_0544).  The structure diagram,
 *  `docs/structure.puml` and the SVG drawn from it, is exempt too and needs no line there: this reads
 *  Markdown only.
 */
object CheckEntryIds:

  /** An entry ID as a whole word. */
  private val EntryId = """\b[FDRL]_\d{4}\b""".r

  /** Pages only. */
  private val Extensions = Set(".md")

  /** The reader-facing documents. */
  val DefaultRoots: Vector[Path] = Vector("docs/src", "README.md", "CHANGELOG.md").map(Paths.get(_))

  /** The maintainer pages granted the rule's exemption (D_0544): their IDs lead a maintainer to the reasoning in
   *  `Done.md` and `DesignNotes.md`.  A page is added here only once Lycogrypho has granted it. */
  val Exempt: Set[String] = Set("developer.md")

  /** Every `path:line: id` under `roots` that names an entry.
   *
   *  @param roots the directories or files to scan
   *  @return one finding per ID, in file and line order
   */
  def offences(roots: Seq[Path]): Vector[String] =
    roots.toVector.flatMap(Files.walk(_, Extensions))
      .filterNot(p => Exempt.contains(p.getFileName.toString))
      .flatMap { path =>
        Files.read(path).linesIterator.zipWithIndex.flatMap { (line, i) =>
          EntryId.findAllIn(line).map(id => s"$path:${i + 1}: $id")
        }
      }

  /** The check, as an exit code, over the given paths or [[DefaultRoots]].
   *
   *  @param args paths to scan; empty means the default
   *  @return 1 when a page names an entry, 0 otherwise
   */
  def run(args: Seq[String]): Int =
    val roots = if args.isEmpty then DefaultRoots else args.toVector.map(Paths.get(_))
    Files.report(
      offences(roots),
      n => s"$n entry ID(s) in the published pages",
      "state the fact without the ID or the history (METHODOLOGY-WRITING §16.2 rule 10)")
