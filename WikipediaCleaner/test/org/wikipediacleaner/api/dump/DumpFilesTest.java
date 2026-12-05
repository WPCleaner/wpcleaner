/*
 *  WPCleaner: A tool to help on Wikipedia maintenance tasks.
 *  Copyright (C) 2026  Nicolas Vervelle
 *
 *  See README.txt file for licensing information.
 */


package org.wikipediacleaner.api.dump;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.File;
import java.io.IOException;
import java.io.OutputStream;
import java.io.OutputStreamWriter;
import java.io.Writer;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.List;
import java.util.stream.Collectors;

import org.apache.commons.compress.compressors.bzip2.BZip2CompressorOutputStream;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.wikipediacleaner.api.constants.EnumWikipedia;
import org.wikipediacleaner.api.constants.EnumWikipediaUtils;
import org.wikipediacleaner.api.data.Page;


/**
 * Tests for dumps made of several files (MediaWiki Content File Exports).
 */
public class DumpFilesTest {

  @Rule
  public TemporaryFolder folder = new TemporaryFolder();

  private static final String HEADER =
      "<mediawiki xmlns=\"http://www.mediawiki.org/xml/export-0.11/\" version=\"0.11\" xml:lang=\"en\">\n" +
      "  <siteinfo><dbname>frwiki</dbname><generator>MediaWiki Content File Export 0.3.31</generator></siteinfo>\n";

  /**
   * Create a compressed dump file.
   * 
   * @param dir Directory.
   * @param name File name.
   * @param pages Pages as {id, ns, title, text}.
   * @param twoStreams True to write the content as two concatenated bzip2 streams.
   */
  private static File createDumpFile(File dir, String name, String[][] pages, boolean twoStreams) throws IOException {
    StringBuilder content = new StringBuilder(HEADER);
    for (String[] page : pages) {
      content.append("  <page>\n    <title>").append(page[2]).append("</title>\n")
          .append("    <ns>").append(page[1]).append("</ns>\n")
          .append("    <id>").append(page[0]).append("</id>\n")
          .append("    <revision>\n      <id>").append(page[0]).append("00</id>\n")
          .append("      <parentid>1</parentid>\n")
          .append("      <contributor><username>Bot</username><id>42</id></contributor>\n")
          .append("      <origin>").append(page[0]).append("00</origin>\n")
          .append("      <model>wikitext</model>\n      <format>text/x-wiki</format>\n")
          .append("      <text bytes=\"10\" sha1=\"x\" xml:space=\"preserve\">").append(page[3]).append("</text>\n")
          .append("    </revision>\n  </page>\n");
    }
    content.append("</mediawiki>\n");
    byte[] bytes = content.toString().getBytes(StandardCharsets.UTF_8);
    File file = new File(dir, name);
    try (OutputStream os = Files.newOutputStream(file.toPath())) {
      int split = twoStreams ? bytes.length / 2 : bytes.length;
      try (BZip2CompressorOutputStream bz = new BZip2CompressorOutputStream(new NoCloseOutputStream(os))) {
        bz.write(bytes, 0, split);
      }
      if (twoStreams) {
        try (BZip2CompressorOutputStream bz = new BZip2CompressorOutputStream(new NoCloseOutputStream(os))) {
          bz.write(bytes, split, bytes.length - split);
        }
      }
    }
    return file;
  }

  private static void createChecksums(File dir, String... names) throws IOException {
    try (Writer w = new OutputStreamWriter(Files.newOutputStream(new File(dir, DumpFiles.CHECKSUMS).toPath()), StandardCharsets.UTF_8)) {
      for (String name : names) {
        w.write("0123456789abcdef  " + name + "\n");
      }
    }
  }

  /**
   * Create an export for frwiki in the given date directory.
   */
  private File createExport(File dateDir, boolean checksums) throws IOException {
    Files.createDirectories(dateDir.toPath());
    String n1 = "frwiki-2026-11-01-p3p30.xml.bz2";
    String n2 = "frwiki-2026-11-01-p31p100.xml.bz2";
    String n3 = "frwiki-2026-11-01-p101p2000.xml.bz2";
    createDumpFile(dateDir, n3, new String[][] {{"150", "0", "Third", "C"}, {"151", "1", "Discussion:Third", "c"}}, false);
    createDumpFile(dateDir, n1, new String[][] {{"3", "0", "First", "A &lt;ref&gt;"}}, false);
    createDumpFile(dateDir, n2, new String[][] {{"40", "0", "Second", "B"}}, true);
    if (checksums) {
      createChecksums(dateDir, n2, n3, n1);
    }
    return dateDir;
  }

  private static List<String> names(DumpFiles dump) {
    return dump.getFiles().stream().map(File::getName).collect(Collectors.toList());
  }

  @Test
  public void testSortByPageRange() {
    List<File> files = new ArrayList<>();
    files.add(new File("frwiki-2026-11-01-p8134671p13127317.xml.bz2"));
    files.add(new File("frwiki-2026-11-01-p3p3177057.xml.bz2"));
    files.add(new File("frwiki-2026-11-01-p91783883r200r300.xml.bz2"));
    files.add(new File("frwiki-2026-11-01-p91783883r100r199.xml.bz2"));
    files.add(new File("frwiki-2026-11-01-p13127319p17697228.xml.bz2"));
    DumpFiles.sortFiles(files);
    assertEquals(
        List.of(
            "frwiki-2026-11-01-p3p3177057.xml.bz2",
            "frwiki-2026-11-01-p8134671p13127317.xml.bz2",
            "frwiki-2026-11-01-p13127319p17697228.xml.bz2",
            "frwiki-2026-11-01-p91783883r100r199.xml.bz2",
            "frwiki-2026-11-01-p91783883r200r300.xml.bz2"),
        files.stream().map(File::getName).collect(Collectors.toList()));
  }

  @Test
  public void testSingleFile() throws IOException {
    File file = createDumpFile(folder.getRoot(), "frwiki-20250101-pages-articles.xml.bz2", new String[][] {{"3", "0", "First", "A"}}, false);
    DumpFiles dump = DumpFiles.fromPath(file);
    assertNotNull(dump);
    assertEquals(List.of(file), dump.getFiles());
  }

  @Test
  public void testDateDirectory() throws IOException {
    File dateDir = createExport(new File(new File(folder.getRoot(), "frwiki"), "2026-11-01"), true);
    DumpFiles dump = DumpFiles.fromPath(dateDir);
    assertNotNull(dump);
    assertEquals("frwiki/2026-11-01", dump.getName());
    assertEquals(
        List.of("frwiki-2026-11-01-p3p30.xml.bz2", "frwiki-2026-11-01-p31p100.xml.bz2", "frwiki-2026-11-01-p101p2000.xml.bz2"),
        names(dump));
  }

  @Test
  public void testWikiDirectoryUsesLatestCompleteExport() throws IOException {
    File wikiDir = new File(folder.getRoot(), "frwiki");
    createExport(new File(new File(new File(wikiDir, "2026-10-01"), "xml"), "bzip2"), true);
    // Most recent export is incomplete: no checksums file
    createExport(new File(wikiDir, "2026-11-01"), false);
    DumpFiles dump = DumpFiles.fromPath(wikiDir);
    assertNotNull(dump);
    assertEquals("frwiki/2026-10-01", dump.getName());
    assertEquals(3, dump.getFiles().size());
    assertTrue(dump.getFiles().get(0).getPath().contains("2026-10-01"));
  }

  @Test
  public void testMissingFileListedInChecksums() throws IOException {
    File dateDir = createExport(new File(new File(folder.getRoot(), "frwiki"), "2026-11-01"), true);
    assertTrue(new File(dateDir, "frwiki-2026-11-01-p31p100.xml.bz2").delete());
    assertNull(DumpFiles.fromPath(dateDir));
    assertNull(DumpFiles.fromPath(dateDir.getParentFile()));
  }

  @Test
  public void testProcessAllFiles() throws IOException {
    EnumWikipedia wiki = EnumWikipediaUtils.getFR();
    File dateDir = createExport(new File(new File(folder.getRoot(), "frwiki"), "2026-11-01"), true);
    List<String> seen = new ArrayList<>();
    PageProcessor processor = new PageProcessor() {
      @Override
      public EnumWikipedia getWiki() {
        return wiki;
      }
      @Override
      public boolean isForNamespace(Integer namespace) {
        return (namespace != null) && (namespace.intValue() == 0);
      }
      @Override
      public void processPage(Page page) {
        seen.add(page.getPageId() + ":" + page.getTitle() + ":" + page.getContents() + ":" + page.getRevisionId());
      }
    };
    assertTrue(new DumpProcessor(processor).processDump(dateDir.getParentFile()));
    assertEquals(List.of("3:First:A <ref>:300", "40:Second:B:4000", "150:Third:C:15000"), seen);
  }

  @Test
  public void testProcessReportsErrors() throws IOException {
    File dateDir = createExport(new File(new File(folder.getRoot(), "frwiki"), "2026-11-01"), true);
    Files.write(new File(dateDir, "frwiki-2026-11-01-p31p100.xml.bz2").toPath(), new byte[] {1, 2, 3});
    List<String> seen = new ArrayList<>();
    PageProcessor processor = new PageProcessor() {
      @Override
      public EnumWikipedia getWiki() {
        return EnumWikipediaUtils.getFR();
      }
      @Override
      public boolean isForNamespace(Integer namespace) {
        return true;
      }
      @Override
      public void processPage(Page page) {
        seen.add(page.getTitle());
      }
    };
    assertFalse(new DumpProcessor(processor).processDump(dateDir));
    // Other files are still processed
    assertEquals(List.of("First", "Third", "Discussion:Third"), seen);
  }

  /** Output stream that doesn't close the underlying stream */
  private static class NoCloseOutputStream extends java.io.FilterOutputStream {
    NoCloseOutputStream(OutputStream os) {
      super(os);
    }
    @Override
    public void write(byte[] b, int off, int len) throws IOException {
      out.write(b, off, len);
    }
    @Override
    public void close() throws IOException {
      flush();
    }
  }
}
