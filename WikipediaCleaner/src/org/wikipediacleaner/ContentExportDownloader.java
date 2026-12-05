/*
 *  WPCleaner: A tool to help on Wikipedia maintenance tasks.
 *  Copyright (C) 2026  Nicolas Vervelle
 *
 *  See README.txt file for licensing information.
 */


package org.wikipediacleaner;

import java.io.BufferedReader;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.StringReader;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.StandardCopyOption;
import java.security.DigestInputStream;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.Optional;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.wikipediacleaner.api.APIFactory;
import org.wikipediacleaner.api.dump.DumpFiles;

/**
 * Downloader for <a href="https://wikitech.wikimedia.org/wiki/MediaWiki_Content_File_Exports">MediaWiki Content File Exports</a>.
 *
 * <p>The remote layout is <code>&lt;base URL&gt;/&lt;wiki&gt;/&lt;date&gt;/xml/bzip2/</code>,
 * with a <code>SHA256SUMS</code> file published only when the export is complete.
 * Files are downloaded in <code>&lt;local directory&gt;/&lt;wiki&gt;/&lt;date&gt;/</code>,
 * checked against their SHA-256, and the <code>SHA256SUMS</code> file is written last
 * so that its presence means the local copy is complete.</p>
 */
class ContentExportDownloader {

  private final static Logger log = LoggerFactory.getLogger(ContentExportDownloader.class);

  /** Pattern for dated directories in a directory listing */
  private final static Pattern DATE_LINK = Pattern.compile("href=\"(\\d{4}-\\d{2}-\\d{2})/\"");

  /** Wiki code (for example frwiki) */
  private final String wikiCode;

  /** Base URL (for example https://dumps.wikimedia.org/other/mediawiki_content_current) */
  private final String baseUrl;

  /** Local directory */
  private final String localDir;

  /** HTTP client */
  private final HttpClient client;

  /**
   * @param wikiCode Wiki code.
   * @param baseUrl Base URL.
   * @param localDir Local directory.
   */
  ContentExportDownloader(String wikiCode, String baseUrl, String localDir) {
    this.wikiCode = wikiCode;
    this.baseUrl = (baseUrl != null) && baseUrl.endsWith("/") ? baseUrl.substring(0, baseUrl.length() - 1) : baseUrl;
    this.localDir = localDir;
    this.client = HttpClient.newBuilder()
        .followRedirects(HttpClient.Redirect.NORMAL)
        .connectTimeout(Duration.ofMinutes(1))
        .build();
  }

  /**
   * Download the most recent complete export.
   *
   * @return 0=OK, 1=Nothing to do, 2=Error.
   */
  int download() {
    if ((wikiCode == null) || (baseUrl == null) || (localDir == null)) {
      log.error("Usage: DumpDownloader <wiki> <base URL> <local directory>");
      return DumpDownloader.CODE_ERROR;
    }
    try {
      // List available exports, most recent first
      String wikiUrl = baseUrl + "/" + wikiCode + "/";
      Optional<String> listing = getString(wikiUrl);
      if (listing.isEmpty()) {
        log.error("Unable to list exports at {}", wikiUrl);
        return DumpDownloader.CODE_ERROR;
      }
      TreeSet<String> dates = new TreeSet<>();
      Matcher matcher = DATE_LINK.matcher(listing.get());
      while (matcher.find()) {
        dates.add(matcher.group(1));
      }

      // Use the most recent complete export
      for (String date : dates.descendingSet()) {
        File destDir = new File(new File(localDir, wikiCode), date);
        if (new File(destDir, DumpFiles.CHECKSUMS).isFile()) {
          log.info("Export {} is already downloaded in {}", date, destDir.getAbsolutePath());
          return DumpDownloader.CODE_NOTHING_TO_DO;
        }
        String dateUrl = wikiUrl + date + "/xml/bzip2/";
        Optional<String> checksums = getString(dateUrl + DumpFiles.CHECKSUMS);
        if (checksums.isEmpty()) {
          log.info("Export {} is not complete yet", date);
          continue;
        }
        return downloadExport(dateUrl, destDir, checksums.get());
      }
      log.warn("No complete export found at {}", wikiUrl);
      return DumpDownloader.CODE_ERROR;
    } catch (IOException e) {
      log.error("Error downloading export", e);
      return DumpDownloader.CODE_ERROR;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      log.error("Download interrupted", e);
      return DumpDownloader.CODE_ERROR;
    }
  }

  /**
   * Download every file of an export.
   *
   * @param dateUrl URL of the export.
   * @param destDir Local directory for the export.
   * @param checksumsContent Content of the checksums file.
   * @return 0=OK, 2=Error.
   * @throws IOException Error downloading.
   * @throws InterruptedException Download interrupted.
   */
  private int downloadExport(String dateUrl, File destDir, String checksumsContent)
      throws IOException, InterruptedException {
    DumpFiles.Checksums checksums = DumpFiles.parseChecksums(
        new BufferedReader(new StringReader(checksumsContent)));
    if (checksums.fileNames.isEmpty()) {
      log.error("No file listed in {}{}", dateUrl, DumpFiles.CHECKSUMS);
      return DumpDownloader.CODE_ERROR;
    }
    Files.createDirectories(destDir.toPath());
    List<String> failed = new ArrayList<>();
    for (int i = 0; i < checksums.fileNames.size(); i++) {
      String fileName = checksums.fileNames.get(i);
      String expected = checksums.sha256.get(i);
      File destFile = new File(destDir, fileName);
      if (destFile.isFile() && expected.equals(sha256(destFile))) {
        log.info("File {} is already downloaded", fileName);
        continue;
      }
      if (!downloadFile(dateUrl + fileName, destFile, expected)) {
        failed.add(fileName);
      }
    }
    if (!failed.isEmpty()) {
      log.error("Unable to download {}", failed);
      return DumpDownloader.CODE_ERROR;
    }

    // Checksums file written last: its presence means the export is complete
    File tmpChecksums = new File(destDir, DumpFiles.CHECKSUMS + ".tmp");
    Files.writeString(tmpChecksums.toPath(), checksumsContent, StandardCharsets.UTF_8);
    Files.move(
        tmpChecksums.toPath(), new File(destDir, DumpFiles.CHECKSUMS).toPath(),
        StandardCopyOption.REPLACE_EXISTING);
    log.info("Export downloaded in {}", destDir.getAbsolutePath());
    return DumpDownloader.CODE_OK;
  }

  /**
   * Download a file and check its SHA-256.
   *
   * @param url URL of the file.
   * @param destFile Local file.
   * @param expectedSha256 Expected SHA-256 (hexadecimal).
   * @return True if the file has been downloaded and checked.
   * @throws IOException Error downloading.
   * @throws InterruptedException Download interrupted.
   */
  private boolean downloadFile(String url, File destFile, String expectedSha256)
      throws IOException, InterruptedException {
    log.info("Downloading {}", url);
    File tmpFile = new File(destFile.getParentFile(), destFile.getName() + ".tmp");
    HttpResponse<InputStream> response = client.send(
        request(url), HttpResponse.BodyHandlers.ofInputStream());
    if (response.statusCode() != 200) {
      response.body().close();
      log.warn("Unable to download {}: HTTP {}", url, response.statusCode());
      return false;
    }
    MessageDigest digest = newDigest();
    try (InputStream is = new DigestInputStream(response.body(), digest);
         OutputStream os = Files.newOutputStream(tmpFile.toPath())) {
      is.transferTo(os);
    }
    String actual = HexFormat.of().formatHex(digest.digest());
    if (!actual.equals(expectedSha256)) {
      log.warn("Checksum mismatch for {}: expected {}, got {}", url, expectedSha256, actual);
      Files.deleteIfExists(tmpFile.toPath());
      return false;
    }
    Files.move(tmpFile.toPath(), destFile.toPath(), StandardCopyOption.REPLACE_EXISTING);
    log.info("Retrieved {}", destFile.getName());
    return true;
  }

  /**
   * @param url URL.
   * @return Content of the URL, or empty if not available.
   * @throws IOException Error accessing the URL.
   * @throws InterruptedException Request interrupted.
   */
  private Optional<String> getString(String url) throws IOException, InterruptedException {
    HttpResponse<String> response = client.send(
        request(url), HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8));
    if (response.statusCode() != 200) {
      log.debug("HTTP {} for {}", response.statusCode(), url);
      return Optional.empty();
    }
    return Optional.of(response.body());
  }

  /**
   * @param url URL.
   * @return HTTP request.
   */
  private HttpRequest request(String url) {
    return HttpRequest.newBuilder(URI.create(url))
        .header("User-Agent", APIFactory.userAgent())
        .GET()
        .build();
  }

  /**
   * @param file File.
   * @return SHA-256 of the file (hexadecimal).
   * @throws IOException Error reading the file.
   */
  private static String sha256(File file) throws IOException {
    MessageDigest digest = newDigest();
    try (InputStream is = new DigestInputStream(Files.newInputStream(file.toPath()), digest)) {
      is.transferTo(OutputStream.nullOutputStream());
    }
    return HexFormat.of().formatHex(digest.digest());
  }

  /**
   * @return SHA-256 digest.
   */
  private static MessageDigest newDigest() {
    try {
      return MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException(e);
    }
  }
}
