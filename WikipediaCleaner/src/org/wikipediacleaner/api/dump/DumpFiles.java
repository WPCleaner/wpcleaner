/*
 *  WPCleaner: A tool to help on Wikipedia maintenance tasks.
 *  Copyright (C) 2026  Nicolas Vervelle
 *
 *  See README.txt file for licensing information.
 */


package org.wikipediacleaner.api.dump;

import java.io.BufferedReader;
import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;


/**
 * Set of files making up a wiki dump.
 *
 * <p>Two kinds of dumps are supported:</p>
 * <ul>
 *   <li>Legacy XML dumps: a single file (for example <code>frwiki-20250101-pages-articles.xml.bz2</code>).</li>
 *   <li><a href="https://wikitech.wikimedia.org/wiki/MediaWiki_Content_File_Exports">MediaWiki Content File Exports</a>:
 *       several files split by page id ranges (for example <code>frwiki-2026-11-01-p3p3177057.xml.bz2</code>),
 *       stored in a <code>&lt;wiki&gt;/&lt;date&gt;/</code> directory
 *       (optionally with an <code>xml/bzip2/</code> sub-directory as on the dumps server),
 *       along with a <code>SHA256SUMS</code> file that is only present when the export is complete.</li>
 * </ul>
 *
 * <p>The path given to {@link #fromPath(File)} can be:</p>
 * <ul>
 *   <li>a single dump file,</li>
 *   <li>a dated directory (<code>.../frwiki/2026-11-01</code>) containing the files of one export,</li>
 *   <li>a wiki directory (<code>.../frwiki</code>) containing dated directories: the most recent complete export is used.</li>
 * </ul>
 */
public class DumpFiles {

  /** Logger */
  private static final Logger log = LoggerFactory.getLogger(DumpFiles.class);

  /** Name of the file containing checksums, present only when an export is complete */
  public static final String CHECKSUMS = "SHA256SUMS";

  /** Extension of dump files */
  private static final String EXTENSION = ".xml.bz2";

  /** Pattern for dated directories */
  private static final Pattern DATE_DIR = Pattern.compile("\\d{4}-\\d{2}-\\d{2}");

  /** Pattern for the page/revision ranges in the name of a dump file */
  private static final Pattern RANGE = Pattern.compile(
      "-p(\\d+)(?:p(\\d+)|r(\\d+)r(\\d+))" + Pattern.quote(EXTENSION) + "$");

  /** Ordered list of files */
  private final List<File> files;

  /** Description of the dump */
  private final String name;

  /**
   * @param files Ordered list of files.
   * @param name Description of the dump.
   */
  private DumpFiles(List<File> files, String name) {
    this.files = Collections.unmodifiableList(files);
    this.name = name;
  }

  /**
   * @return Ordered list of files making up the dump.
   */
  public List<File> getFiles() {
    return files;
  }

  /**
   * @return Description of the dump.
   */
  public String getName() {
    return name;
  }

  /**
   * @param path Path to a dump file or to a directory containing a dump.
   * @return True if the path can be used to find a dump.
   */
  public static boolean isPossibleDump(File path) {
    return (path != null) && path.canRead() && (path.isFile() || path.isDirectory());
  }

  /**
   * Find the files making up a dump.
   *
   * @param path Path to a dump file or to a directory containing a dump.
   * @return Dump files, or null if no complete dump was found.
   */
  public static DumpFiles fromPath(File path) {
    if (!isPossibleDump(path)) {
      log.error("Dump path {} is not readable", path);
      return null;
    }

    // Single file (legacy XML dumps)
    if (path.isFile()) {
      return new DumpFiles(Collections.singletonList(path), path.getName());
    }

    // Directory containing an export
    DumpFiles result = fromExportDirectory(path, true);
    if (result != null) {
      return result;
    }

    // Directory containing dated exports: use the most recent complete one
    File[] dateDirs = path.listFiles(f -> f.isDirectory() && DATE_DIR.matcher(f.getName()).matches());
    if ((dateDirs == null) || (dateDirs.length == 0)) {
      log.error("No dump found in {}", path);
      return null;
    }
    Arrays.sort(dateDirs, Comparator.comparing(File::getName).reversed());
    for (File dateDir : dateDirs) {
      result = fromExportDirectory(dateDir, false);
      if (result != null) {
        return result;
      }
      log.info("Skipping incomplete dump in {}", dateDir);
    }
    log.error("No complete dump found in {}", path);
    return null;
  }

  /**
   * Find the files of an export in a directory.
   *
   * @param dir Directory of an export (or its parent containing <code>xml/bzip2/</code>).
   * @param allowWithoutChecksums True to accept an export without a checksums file.
   * @return Dump files, or null if no complete export was found.
   */
  private static DumpFiles fromExportDirectory(File dir, boolean allowWithoutChecksums) {
    File subDir = new File(new File(dir, "xml"), "bzip2");
    File exportDir = subDir.isDirectory() ? subDir : dir;
    String description = buildName(dir);

    // Use the checksums file when available: it lists every file of a complete export
    File checksums = new File(exportDir, CHECKSUMS);
    if (checksums.isFile()) {
      try {
        List<File> files = new ArrayList<>();
        for (String fileName : readChecksums(checksums).fileNames) {
          File file = new File(exportDir, fileName);
          if (!file.isFile() || !file.canRead()) {
            log.warn("File {} listed in {} is missing", file, checksums);
            return null;
          }
          files.add(file);
        }
        if (files.isEmpty()) {
          return null;
        }
        sortFiles(files);
        return new DumpFiles(files, description);
      } catch (IOException e) {
        log.error("Unable to read {}", checksums, e);
        return null;
      }
    }

    // Without checksums file, use the dump files found in the directory
    if (!allowWithoutChecksums) {
      return null;
    }
    File[] found = exportDir.listFiles(f -> f.isFile() && f.getName().endsWith(EXTENSION));
    if ((found == null) || (found.length == 0)) {
      return null;
    }
    log.warn("No {} file in {}, unable to check that the dump is complete", CHECKSUMS, exportDir);
    List<File> files = new ArrayList<>(Arrays.asList(found));
    sortFiles(files);
    return new DumpFiles(files, description);
  }

  /**
   * @param dir Directory of an export.
   * @return Description of the export (for example <code>frwiki/2026-11-01</code>).
   */
  private static String buildName(File dir) {
    File parent = dir.getAbsoluteFile().getParentFile();
    if ((parent != null) && DATE_DIR.matcher(dir.getName()).matches()) {
      return parent.getName() + "/" + dir.getName();
    }
    return dir.getName();
  }

  /**
   * Sort files by page id ranges (and revision id ranges), falling back on the name.
   *
   * @param files List of files to sort.
   */
  static void sortFiles(List<File> files) {
    files.sort(Comparator
        .comparing((File f) -> getRange(f.getName()), Comparator.nullsLast(Comparator.naturalOrder()))
        .thenComparing(File::getName));
  }

  /**
   * @param fileName File name.
   * @return Range for sorting (page id then first revision id) or null.
   */
  private static Range getRange(String fileName) {
    Matcher matcher = RANGE.matcher(fileName);
    if (!matcher.find()) {
      return null;
    }
    long page = Long.parseLong(matcher.group(1));
    long revision = (matcher.group(3) != null) ? Long.parseLong(matcher.group(3)) : 0;
    return new Range(page, revision);
  }

  /**
   * Content of a checksums file.
   */
  public static class Checksums {

    /** File names, in the order of the checksums file */
    public final List<String> fileNames = new ArrayList<>();

    /** SHA-256 checksums (hexadecimal), in the same order as file names */
    public final List<String> sha256 = new ArrayList<>();
  }

  /**
   * Read a checksums file (format of <code>sha256sum</code>).
   *
   * @param file Checksums file.
   * @return Content of the checksums file.
   * @throws IOException Error reading the file.
   */
  public static Checksums readChecksums(File file) throws IOException {
    try (BufferedReader reader = Files.newBufferedReader(file.toPath(), StandardCharsets.UTF_8)) {
      return parseChecksums(reader);
    }
  }

  /**
   * Parse the content of a checksums file (format of <code>sha256sum</code>).
   *
   * @param reader Reader on the checksums.
   * @return Content of the checksums file.
   * @throws IOException Error reading the content.
   */
  public static Checksums parseChecksums(BufferedReader reader) throws IOException {
    Checksums result = new Checksums();
    String line;
    while ((line = reader.readLine()) != null) {
      line = line.trim();
      int space = line.indexOf(' ');
      if (line.isEmpty() || (space < 0)) {
        continue;
      }
      String fileName = line.substring(space + 1).trim();
      if (fileName.startsWith("*")) {
        fileName = fileName.substring(1); // Binary mode marker
      }
      // Only keep the file name: files are expected in the same directory
      int slash = fileName.lastIndexOf('/');
      if (slash >= 0) {
        fileName = fileName.substring(slash + 1);
      }
      if (!fileName.isEmpty()) {
        result.sha256.add(line.substring(0, space).toLowerCase());
        result.fileNames.add(fileName);
      }
    }
    return result;
  }

  /**
   * Range of a dump file, used for sorting.
   */
  private record Range(long page, long revision) implements Comparable<Range> {

    @Override
    public int compareTo(Range other) {
      int compare = Long.compare(page, other.page);
      return (compare != 0) ? compare : Long.compare(revision, other.revision);
    }
  }
}
