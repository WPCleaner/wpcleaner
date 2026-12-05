/*
 *  WPCleaner: A tool to help on Wikipedia maintenance tasks.
 *  Copyright (C) 2016  Nicolas Vervelle
 *
 *  See README.txt file for licensing information.
 */


package org.wikipediacleaner.api.dump;

import java.io.BufferedInputStream;
import java.io.File;
import java.io.FileInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.Reader;
import java.nio.charset.StandardCharsets;

import javax.xml.parsers.SAXParser;
import javax.xml.parsers.SAXParserFactory;

import org.apache.commons.compress.compressors.bzip2.BZip2CompressorInputStream;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.xml.sax.InputSource;


/**
 * Wiki dumps processor.
 * 
 * <p>Handles both legacy XML dumps (a single file) and
 * MediaWiki Content File Exports (several files), see {@link DumpFiles}.</p>
 */
public class DumpProcessor {

  /** Logger */
  private final Logger log = LoggerFactory.getLogger(DumpProcessor.class);

  /** Page processor */
  private final PageProcessor pageProcessor;

  /**
   * Create a wiki dumps processor.
   * 
   * @param pageProcessor Page processor.
   */
  public DumpProcessor(PageProcessor pageProcessor) {
    this.pageProcessor = pageProcessor;
  }

  /**
   * Process a wiki dump.
   * 
   * @param path File containing the wiki dump, or directory containing the files of the dump.
   * @return True if every file of the dump has been processed without error.
   */
  public boolean processDump(File path) {
    if (path == null) {
      return false;
    }
    return processDump(DumpFiles.fromPath(path));
  }

  /**
   * Process a wiki dump.
   * 
   * @param dump Files of the wiki dump.
   * @return True if every file of the dump has been processed without error.
   */
  public boolean processDump(DumpFiles dump) {
    if (dump == null) {
      return false;
    }
    log.info("Starting dump processing for {} ({} files)", dump.getName(), dump.getFiles().size());
    DumpHandler dh = new DumpHandler();
    dh.setPageProcessor(pageProcessor);
    boolean ok = true;
    for (File file : dump.getFiles()) {
      ok &= processFile(file, dh);
    }
    log.info("Finishing dump processing for {}", dump.getName());
    return ok;
  }

  /**
   * Process one file of a wiki dump.
   * 
   * @param file File of the wiki dump.
   * @param dh SAX handler.
   * @return True if the file has been processed without error.
   */
  private boolean processFile(File file, DumpHandler dh) {
    log.info("Starting dump file processing for {}", file.getName());
    try (InputStream is = openFile(file)) {
      SAXParserFactory factory = SAXParserFactory.newInstance();
      SAXParser parser = factory.newSAXParser();
      Reader reader = new InputStreamReader(is, StandardCharsets.UTF_8);
      parser.parse(new InputSource(reader), dh);
      log.info("Finishing dump file processing for {}", file.getName());
      return true;
    } catch (Exception e) {
      log.error("Error processing dump file {}", file.getName(), e);
      return false;
    } finally {
      dh.reset();
    }
  }

  /**
   * @param file File of the wiki dump.
   * @return Stream on the uncompressed content of the file.
   * @throws IOException Error opening the file.
   */
  private InputStream openFile(File file) throws IOException {
    InputStream is = new BufferedInputStream(new FileInputStream(file));
    if (file.getName().endsWith(".bz2")) {
      // Files may be made of several concatenated bzip2 streams
      return new BZip2CompressorInputStream(is, true);
    }
    return is;
  }
}
