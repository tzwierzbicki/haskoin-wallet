//! Keep one private original for the lifetime of the preview. Repeating
//! the command at save time could change the balances or statement date.

use crate::state::Problem;
use gtk::glib;
use hw_client::{Client, Report, ReportFilter};
use std::{
    fs::{self, File, OpenOptions},
    io::{self, Read},
    os::unix::fs::OpenOptionsExt,
    path::{Path, PathBuf},
    process::Command,
};

pub(super) struct Artifact {
    path: PathBuf,
}

impl Drop for Artifact {
    fn drop(&mut self) {
        // This directory was created just for this command. Also clean up
        // partial output if hw returned an error.
        if let Some(dir) = self.path.parent() {
            let _ = fs::remove_dir_all(dir);
        }
    }
}

impl Artifact {
    pub fn generate(
        client: &Client,
        report: &Report,
        filter: &ReportFilter,
    ) -> Result<Self, Problem> {
        let dir = glib::mkdtemp(std::env::temp_dir().join("hw-report-XXXXXX"))
            .ok_or("Could not create a private directory for the report.")?;
        let file = Self {
            path: dir.join(report.filename()),
        };
        client.export(report, filter, &file.path)?;
        Ok(file)
    }

    pub fn path(&self) -> &Path {
        &self.path
    }

    pub fn save(&self, destination: &Path) -> Result<(), &'static str> {
        let mut source =
            File::open(&self.path).map_err(|_| "Reopen the preview to generate the file again.")?;
        let mut output = OpenOptions::new()
            .create_new(true)
            .write(true)
            .mode(0o600)
            .open(destination)
            .map_err(|e| match e.kind() {
                io::ErrorKind::AlreadyExists => "A file already exists. Choose a new name.",
                _ => "Could not create the file. Choose a writable folder.",
            })?;
        if io::copy(&mut source, &mut output)
            .and_then(|_| output.sync_all())
            .is_err()
        {
            let _ = fs::remove_file(destination);
            return Err("Could not finish saving. Check the available space.");
        }
        Ok(())
    }

    pub fn journal(&self) -> Option<(String, bool)> {
        const LIMIT: usize = 128 * 1024;
        let mut bytes = Vec::new();
        File::open(&self.path)
            .ok()?
            .take(LIMIT as u64 + 1)
            .read_to_end(&mut bytes)
            .ok()?;
        let more = bytes.len() > LIMIT;
        if more {
            // Stop on a UTF-8 character boundary, even for very long labels.
            let end =
                std::str::from_utf8(&bytes[..LIMIT]).map_or_else(|e| e.valid_up_to(), str::len);
            bytes.truncate(end);
        }
        Some((String::from_utf8(bytes).ok()?, more))
    }

    pub fn pages(&self) -> Option<u32> {
        let output = Command::new("pdfinfo")
            .env("LC_ALL", "C")
            .arg(&self.path)
            .output()
            .ok()?;
        let text = std::str::from_utf8(&output.stdout).ok()?;
        text.lines()
            .find_map(|line| line.strip_prefix("Pages:")?.trim().parse().ok())
            .filter(|&pages| output.status.success() && pages > 0)
    }

    pub fn render(&self, page: u32) -> Option<Vec<u8>> {
        let n = page.to_string();
        let output = Command::new("pdftoppm")
            .args([
                "-f",
                &n,
                "-l",
                &n,
                "-scale-to",
                "1200",
                "-png",
                "-singlefile",
            ])
            .arg(&self.path)
            .output()
            .ok()?;
        output.status.success().then_some(output.stdout)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::report_writer;
    use std::os::unix::fs::{PermissionsExt, symlink};

    #[test]
    fn an_incomplete_statement_returns_the_sync_reason_instead_of_a_savable_file() {
        let fake = crate::test_support::refusal(include_str!(
            "../../../../hw-client/tests/fixtures/reasons/reason-syncfirst.json"
        ));
        let report = Report::Balances {
            portfolio: hw_client::PortfolioScope {
                fingerprint: 0xbc560f95,
                wallet: 0,
                portfolio: 1,
            },
            date: None,
            holder: String::new(),
        };
        let refusal = Artifact::generate(&fake.client(), &report, &ReportFilter::All)
            .err()
            .expect("a refused statement has no preview file");
        assert_eq!(refusal.reason(), Some(hw_client::Reason::SyncFirst));
    }

    #[test]
    fn closing_without_saving_removes_the_private_original() {
        let fake = report_writer();
        let file =
            Artifact::generate(&fake.client(), &Report::Journal, &ReportFilter::All).unwrap();
        let dir = file.path().parent().unwrap().to_owned();
        assert!(dir.is_dir());
        drop(file);
        assert!(!dir.exists());
    }

    #[test]
    fn save_copies_the_original_bytes_without_running_hw_again() {
        let fake = report_writer();
        let file = Artifact::generate(&fake.client(), &Report::Sheet, &ReportFilter::All).unwrap();
        let path = fake.directory.join("Copy.ods");
        file.save(&path).unwrap();
        drop(file);
        assert_eq!(fs::read(&path).unwrap(), b"a\0b\n");
        assert_eq!(path.metadata().unwrap().permissions().mode() & 0o777, 0o600);
    }

    #[test]
    fn saving_preserves_an_existing_file_and_refuses_a_dangling_link() {
        let fake = report_writer();
        let file =
            Artifact::generate(&fake.client(), &Report::Journal, &ReportFilter::All).unwrap();
        let path = fake.directory.join("existing");
        fs::write(&path, b"keep me").unwrap();
        assert_eq!(
            file.save(&path),
            Err("A file already exists. Choose a new name.")
        );
        assert_eq!(fs::read(path).unwrap(), b"keep me");
        let link = fake.directory.join("link");
        let target = fake.directory.join("missing");
        symlink(&target, &link).unwrap();
        assert_eq!(
            file.save(&link),
            Err("A file already exists. Choose a new name.")
        );
        assert!(!target.exists());
    }
}
