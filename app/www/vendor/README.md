# app/www/vendor — third-party JavaScript shipped with the app

Used only to save plots as PDF in the browser. Downloaded on 2026-11-28 from the addresses below. Do not edit these
files; replace them with a new download and update this table.

| File | Source | Version | md5 | Licence |
|---|---|---|---|---|
| `jspdf.umd.min.js` | https://cdn.jsdelivr.net/npm/jspdf@2.5.1/dist/jspdf.umd.min.js | 2.5.1 (stated in the file header) | 4b16d1b6023fa7271c62b3dee913c3ca | MIT; also contains code under other permissive notices (Adobe JPEG encoder BSD-3, FPDF, omggif MIT, md5 by Joseph Myers, colour parser by Stoyan Stefanov), kept in the file |
| `svg2pdf.umd.min.js` | https://cdn.jsdelivr.net/npm/svg2pdf.js@2.2.3/dist/svg2pdf.umd.min.js | 2.2.3 (from the download address; the file does not state it) | 9f9cf4055c14f6e21253de84f30926ae | MIT (yWorks GmbH, Vitaly Puzrin); contains Microsoft tslib (0BSD) |

jsPDF 2.5.1 has published denial-of-service advisories (CVE-2025-29907, CVE-2025-57810) for untrusted input; here its
only input is the app's own plot, drawn in the visitor's own browser.
