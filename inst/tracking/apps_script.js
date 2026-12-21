/**
 * @OnlyCurrentDoc
 */

// Store of the anonymous usage events of the SAVM app.
// Paste into the Apps Script editor of the tracking Google Sheet
// (Extensions > Apps Script) and deploy as a web app: see README.md.
// @OnlyCurrentDoc limits the script's access to this one spreadsheet.

var SHEET_NAME = "events";
var FIELDS = ["session", "event", "instance", "version", "n_points"];

function doPost(e) {
  var params = (e && e.parameter) || {};
  var row = [new Date()];
  FIELDS.forEach(function (field) {
    row.push(String(params[field] || "").slice(0, 64));
  });

  var lock = LockService.getScriptLock();
  lock.waitLock(10000);
  try {
    var spreadsheet = SpreadsheetApp.getActiveSpreadsheet();
    var sheet = spreadsheet.getSheetByName(SHEET_NAME);
    if (!sheet) {
      sheet = spreadsheet.insertSheet(SHEET_NAME);
      sheet.appendRow(["timestamp"].concat(FIELDS));
    }
    sheet.appendRow(row);
  } finally {
    lock.releaseLock();
  }

  return ContentService.createTextOutput("ok");
}
