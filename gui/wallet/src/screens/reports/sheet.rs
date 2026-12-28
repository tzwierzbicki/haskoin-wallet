//! Read the visible cells of a spreadsheet written by hw.

use quick_xml::{
    Reader, XmlVersion,
    escape::resolve_xml_entity,
    events::{BytesStart, Event},
    name::QName,
};
use std::{
    fmt::Display,
    io::{BufRead, BufReader},
    path::Path,
    process::{Command, Stdio},
};

// One header followed by at most ten data rows per worksheet.
const ROW_LIMIT: usize = 11;
const WORKBOOK: QName<'_> = QName(b"office:spreadsheet");
const TABLE: QName<'_> = QName(b"table:table");
const ROW: QName<'_> = QName(b"table:table-row");
const CELL: QName<'_> = QName(b"table:table-cell");
const PARAGRAPH: QName<'_> = QName(b"text:p");
const SPACE: QName<'_> = QName(b"text:s");
const INCOMPLETE: &str = "The spreadsheet content is incomplete.";

pub(super) struct Sheet {
    pub name: String,
    pub rows: Vec<Vec<String>>,
    pub truncated: bool,
}

pub(super) fn preview(path: &Path) -> Result<Vec<Sheet>, String> {
    let mut child = Command::new("unzip")
        .args(["-p", "--"])
        .arg(path)
        .arg("content.xml")
        .env_remove("UNZIP")
        .env_remove("UNZIPOPT")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .map_err(|error| format!("Could not start unzip. {error}"))?;
    let input = child.stdout.take().expect("piped unzip output");
    let sheets = Content::new(BufReader::new(input)).sheets();
    if sheets.is_err() {
        let _ = child.kill();
    }
    let status = child.wait();
    let sheets = sheets?;
    if !status.map_err(read_error)?.success() {
        return Err("Could not extract the spreadsheet content.".into());
    }
    Ok(sheets)
}

struct Content<R> {
    xml: Reader<R>,
    buffer: Vec<u8>,
}

impl<R: BufRead> Content<R> {
    fn new(input: R) -> Self {
        Self {
            xml: Reader::from_reader(input),
            buffer: Vec::new(),
        }
    }

    fn event(&mut self) -> Result<Event<'_>, String> {
        self.buffer.clear();
        let event = self
            .xml
            .read_event_into(&mut self.buffer)
            .map_err(read_error)?;
        if matches!(event, Event::DocType(_)) {
            return Err("The spreadsheet contains an unexpected XML document type.".into());
        }
        Ok(event)
    }

    fn sheets(mut self) -> Result<Vec<Sheet>, String> {
        let mut sheets = Vec::new();
        let mut in_workbook = false;
        loop {
            match self.event()? {
                Event::Start(start) if start.name() == WORKBOOK => in_workbook = true,
                Event::End(end) if end.name() == WORKBOOK => in_workbook = false,
                Event::Start(start) if in_workbook && start.name() == TABLE => {
                    let name =
                        attribute(&start, b"table:name")?.ok_or("A worksheet has no name.")?;
                    sheets.push(self.worksheet(name)?);
                }
                Event::Eof if in_workbook => return Err(INCOMPLETE.into()),
                Event::Eof if sheets.is_empty() => {
                    return Err("The spreadsheet contains no worksheets.".into());
                }
                Event::Eof => return Ok(sheets),
                _ => {}
            }
        }
    }

    fn worksheet(&mut self, name: String) -> Result<Sheet, String> {
        let mut sheet = Sheet {
            name,
            rows: Vec::new(),
            truncated: false,
        };
        loop {
            match self.event()? {
                Event::Start(start) if start.name() == ROW => {
                    if sheet.rows.len() == ROW_LIMIT {
                        // Later worksheets still need previews. Stream past
                        // the omitted rows without decoding their cells.
                        self.xml
                            .read_to_end_into(TABLE, &mut self.buffer)
                            .map_err(read_error)?;
                        sheet.truncated = true;
                        return Ok(sheet);
                    }
                    sheet.rows.push(self.row()?);
                }
                Event::End(end) if end.name() == TABLE => return Ok(sheet),
                Event::Eof => return Err(INCOMPLETE.into()),
                _ => {}
            }
        }
    }

    fn row(&mut self) -> Result<Vec<String>, String> {
        let mut cells = Vec::new();
        loop {
            match self.event()? {
                Event::Start(start) if start.name() == CELL => cells.push(self.cell()?),
                Event::Empty(empty) if empty.name() == CELL => cells.push(String::new()),
                Event::End(end) if end.name() == ROW => return Ok(cells),
                Event::Eof => return Err(INCOMPLETE.into()),
                _ => {}
            }
        }
    }

    fn cell(&mut self) -> Result<String, String> {
        let mut cell = String::new();
        let mut in_paragraph = false;
        loop {
            match self.event()? {
                Event::Start(start) if start.name() == PARAGRAPH => in_paragraph = true,
                Event::End(end) if end.name() == PARAGRAPH => in_paragraph = false,
                Event::Text(text) if in_paragraph => {
                    cell.push_str(&text.xml10_content().map_err(read_error)?)
                }
                Event::GeneralRef(reference) if in_paragraph => {
                    if let Some(character) = reference.resolve_char_ref().map_err(read_error)? {
                        cell.push(character);
                    } else {
                        let entity = reference.decode().map_err(read_error)?;
                        cell.push_str(
                            resolve_xml_entity(&entity)
                                .ok_or("A spreadsheet cell has an unknown XML entity.")?,
                        );
                    }
                }
                Event::Empty(empty) if in_paragraph && empty.name() == SPACE => {
                    let count = attribute(&empty, b"text:c")?
                        .map_or(Ok(1), |text| text.parse::<usize>())
                        .map_err(read_error)?;
                    cell.try_reserve(count).map_err(read_error)?;
                    cell.extend(std::iter::repeat_n(' ', count));
                }
                Event::End(end) if end.name() == CELL => return Ok(cell),
                Event::Eof => return Err(INCOMPLETE.into()),
                _ => {}
            }
        }
    }
}

fn attribute(element: &BytesStart<'_>, name: &[u8]) -> Result<Option<String>, String> {
    element
        .try_get_attribute(name)
        .map_err(read_error)?
        .map(|attribute| {
            attribute
                .normalized_value(XmlVersion::Explicit1_0)
                .map(|value| value.into_owned())
                .map_err(read_error)
        })
        .transpose()
}

fn read_error(error: impl Display) -> String {
    format!("Could not read the spreadsheet content. {error}")
}

#[cfg(test)]
mod tests {
    use super::Content;

    #[test]
    fn cells_keep_spaces_escaped_characters_and_empty_columns() {
        let xml = br#"<office:spreadsheet><table:table table:name="Address &amp; notes">
          <table:table-header-rows><table:table-row>
            <table:table-cell><text:p>Network</text:p></table:table-cell>
            <table:table-cell><text:p>Label</text:p></table:table-cell>
            <table:table-cell><text:p>Tags</text:p></table:table-cell>
            <table:table-cell><text:p>Added (UTC)</text:p></table:table-cell>
          </table:table-row></table:table-header-rows>
          <table:table-row>
            <table:table-cell><text:p>btc</text:p></table:table-cell>
            <table:table-cell><text:p><text:s text:c="2"/>Rent &amp; &lt;fees&gt; <text:s text:c="2"/>October<text:s/></text:p></table:table-cell>
            <table:table-cell/>
            <table:table-cell office:date-value="2026-11-14T09:05:33"><text:p>2026-11-14 09:05:33</text:p></table:table-cell>
          </table:table-row>
        </table:table></office:spreadsheet>"#;
        let sheets = Content::new(xml.as_slice()).sheets().unwrap();
        assert_eq!(sheets[0].name, "Address & notes");
        assert_eq!(
            sheets[0].rows,
            [
                ["Network", "Label", "Tags", "Added (UTC)"],
                [
                    "btc",
                    "  Rent & <fees>   October ",
                    "",
                    "2026-11-14 09:05:33"
                ],
            ]
        );
        assert!(!sheets[0].truncated);
    }

    #[test]
    fn each_worksheet_keeps_its_header_and_up_to_ten_data_rows() {
        let header = "<table:table-header-rows><table:table-row><table:table-cell><text:p>Amount</text:p></table:table-cell></table:table-row></table:table-header-rows>";
        let data = "<table:table-row><table:table-cell><text:p>1</text:p></table:table-cell></table:table-row>".repeat(10);
        let extra = "<table:table-row><table:table-cell><text:p>2</text:p></table:table-cell></table:table-row>";
        let xml = format!(
            "<office:spreadsheet><table:table table:name=\"Coins\">{header}{data}{extra}</table:table>\
            <table:table table:name=\"Transactions\">{header}{data}</table:table></office:spreadsheet>"
        );
        let sheets = Content::new(xml.as_bytes()).sheets().unwrap();
        assert_eq!(sheets.len(), 2);
        assert_eq!(sheets[0].name, "Coins");
        assert_eq!(sheets[0].rows.len(), 11);
        assert_eq!(sheets[0].rows[0], ["Amount"]);
        assert_eq!(sheets[0].rows[10], ["1"]);
        assert!(sheets[0].truncated);
        assert_eq!(sheets[1].name, "Transactions");
        assert_eq!(sheets[1].rows.len(), 11);
        assert!(!sheets[1].truncated);
    }
}
