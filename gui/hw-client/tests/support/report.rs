use std::fs;

use hw_client::{Report, ReportFilter};

use super::support::FakeHw;

// A report command writes a file, records each argument separately,
// and returns configurable JSON. Tests change the reply or file action
// to check failure cases without running a wallet.
pub fn exporting(file_action: &str, status: i32) -> FakeHw {
    let fake = FakeHw::new(&format!(
        "if read -r line; then exit 90; fi\nprintf '%s\\n' \"$@\" > \"$0.args\"\ncase \"$1\" in report) output=$6;; *) output=$2;; esac\n{file_action}\ncat \"$0.reply\"\nexit {status}"
    ));
    fs::write(
        fake.directory.join("hw fixture.reply"),
        serde_json::json!({"type":"file", "file":fake.directory.join("output")}).to_string(),
    )
    .unwrap();
    fake
}

pub fn export_arguments(report: &Report, filter: &ReportFilter) -> Vec<String> {
    let fake = exporting("printf fixture > \"$output\"", 0);
    fake.client()
        .export(report, filter, &fake.directory.join("output"))
        .unwrap();
    fs::read_to_string(fake.directory.join("hw fixture.args"))
        .unwrap()
        .lines()
        .skip(1)
        .filter(|line| *line != fake.directory.join("output").to_str().unwrap())
        .map(str::to_owned)
        .collect()
}
