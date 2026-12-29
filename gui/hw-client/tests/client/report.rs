use std::{fs, path::Path};

use hw_client::{Error, PortfolioScope, Report, ReportFilter};

use super::{
    report_support::{export_arguments, exporting},
    support::FakeHw,
};

#[test]
fn a_balance_report_pins_the_chosen_portfolio_date_holder_and_tag() {
    let fake = exporting("printf 'PDF fixture' > \"$output\"", 0);
    let path = fake.directory.join("output");
    let report = Report::Balances {
        portfolio: PortfolioScope {
            fingerprint: 0xbc560f95,
            wallet: 4,
            portfolio: 7,
        },
        date: Some("2024-02-29".parse().unwrap()),
        holder: "--transactions $(false) \"Owner\"".into(),
    };
    fake.client()
        .export(&report, &ReportFilter::Tag("--untagged".into()), &path)
        .unwrap();
    let args = fs::read_to_string(fake.directory.join("hw fixture.args")).unwrap();
    let mut lines = args.lines();
    assert_eq!(lines.next(), Some("report"));
    assert_eq!(
        lines.by_ref().take(4).collect::<Vec<_>>(),
        ["--in-wallet", "bc560f95", "--in-portfolio", "7"]
    );
    assert_eq!(lines.next(), path.to_str());
    assert_eq!(
        lines.collect::<Vec<_>>(),
        [
            "--balances",
            "--date=2024-02-29",
            "--holder=--transactions $(false) \"Owner\"",
            "--tag=--untagged",
            "--json"
        ]
    );
    assert_eq!(fs::read_to_string(&path).unwrap(), "PDF fixture");
}

#[test]
fn an_account_statement_keeps_both_dates_and_the_address_tag_filter() {
    let report = Report::Statement {
        portfolio: PortfolioScope {
            fingerprint: 0xbc560f95,
            wallet: 1,
            portfolio: 2,
        },
        from: Some("2024-01-01".parse().unwrap()),
        to: Some("2024-12-31".parse().unwrap()),
        holder: "".into(),
    };
    assert_eq!(
        export_arguments(&report, &ReportFilter::AddressTag("sales".into())),
        [
            "--in-wallet",
            "bc560f95",
            "--in-portfolio",
            "2",
            "--transactions",
            "--from=2024-01-01",
            "--to=2024-12-31",
            "--address-tag=sales",
            "--json"
        ]
    );
}

#[test]
fn omitted_pdf_dates_keep_the_wallet_defaults() {
    let balances = Report::Balances {
        portfolio: PortfolioScope {
            fingerprint: 0xbc560f95,
            wallet: 0,
            portfolio: 0,
        },
        date: None,
        holder: "".into(),
    };
    assert_eq!(
        export_arguments(&balances, &ReportFilter::Untagged),
        [
            "--in-wallet",
            "bc560f95",
            "--in-portfolio",
            "0",
            "--balances",
            "--untagged",
            "--json"
        ]
    );
    let statement = Report::Statement {
        portfolio: PortfolioScope {
            fingerprint: 0xbc560f95,
            wallet: 0,
            portfolio: 0,
        },
        from: None,
        to: None,
        holder: "".into(),
    };
    assert_eq!(
        export_arguments(&statement, &ReportFilter::All),
        [
            "--in-wallet",
            "bc560f95",
            "--in-portfolio",
            "0",
            "--transactions",
            "--json"
        ]
    );
}

#[test]
fn journal_and_spreadsheet_exports_have_global_scope() {
    for (report, command) in [
        (Report::Journal, "exportjournal"),
        (Report::Sheet, "exportsheet"),
    ] {
        let fake = exporting("printf 'Global fixture' > \"$output\"", 0);
        let path = fake.directory.join("output");
        fake.client()
            .export(&report, &ReportFilter::All, &path)
            .unwrap();
        let args = fs::read_to_string(fake.directory.join("hw fixture.args")).unwrap();
        let mut lines = args.lines();
        assert_eq!(lines.next(), Some(command));
        assert_eq!(lines.next(), path.to_str());
        assert_eq!(lines.collect::<Vec<_>>(), ["--json"]);
    }
}

#[test]
fn journal_supports_address_tags_while_spreadsheets_support_record_tags() {
    assert_eq!(
        export_arguments(
            &Report::Journal,
            &ReportFilter::AddressTag("--tag=other".into())
        ),
        ["--address-tag=--tag=other", "--json"]
    );
    assert_eq!(
        export_arguments(&Report::Sheet, &ReportFilter::Tag("sales".into())),
        ["--tag=sales", "--json"]
    );
    assert_eq!(
        export_arguments(&Report::Sheet, &ReportFilter::Untagged),
        ["--untagged", "--json"]
    );
}

#[test]
fn an_address_tag_is_refused_for_balances_and_spreadsheets_before_running_hw() {
    for report in [
        Report::Balances {
            portfolio: PortfolioScope {
                fingerprint: 0xbc560f95,
                wallet: 0,
                portfolio: 0,
            },
            date: None,
            holder: "".into(),
        },
        Report::Sheet,
    ] {
        let fake = FakeHw::new("exit 99");
        assert!(matches!(
            fake.client().export(
                &report,
                &ReportFilter::AddressTag("sales".into()),
                &fake.directory.join("output")
            ),
            Err(Error::InvalidReport)
        ));
    }
}

#[test]
fn filenames_suggest_the_format_and_explicit_period() {
    assert_eq!(Report::Journal.filename(), "hw.ledger");
    assert_eq!(Report::Journal.extension(), "ledger");
    assert_eq!(Report::Sheet.filename(), "wallet.ods");
    assert_eq!(Report::Sheet.extension(), "ods");
    let balances = Report::Balances {
        portfolio: PortfolioScope {
            fingerprint: 0xbc560f95,
            wallet: 0,
            portfolio: 0,
        },
        date: Some("2024-02-29".parse().unwrap()),
        holder: "".into(),
    };
    assert_eq!(balances.filename(), "balances-2024-02-29.pdf");
    assert_eq!(balances.extension(), "pdf");
    let statement = Report::Statement {
        portfolio: PortfolioScope {
            fingerprint: 0xbc560f95,
            wallet: 0,
            portfolio: 0,
        },
        from: Some("2024-01-01".parse().unwrap()),
        to: Some("2024-12-31".parse().unwrap()),
        holder: "".into(),
    };
    assert_eq!(
        statement.filename(),
        "statement-2024-01-01-to-2024-12-31.pdf"
    );
    assert_eq!(statement.extension(), "pdf");
}

#[test]
fn an_existing_destination_is_preserved_without_running_hw() {
    let fake = exporting("printf 'replacement' > \"$output\"", 0);
    let path = fake.directory.join("output");
    fs::write(&path, "original").unwrap();
    assert!(matches!(
        fake.client()
            .export(&Report::Journal, &ReportFilter::All, &path),
        Err(Error::InvalidReport)
    ));
    assert_eq!(fs::read_to_string(&path).unwrap(), "original");
    assert!(!fake.directory.join("hw fixture.args").exists());
}

#[test]
fn relative_destinations_are_refused_before_running_hw() {
    let fake = FakeHw::new("exit 99");
    assert!(matches!(
        fake.client().export(
            &Report::Journal,
            &ReportFilter::All,
            Path::new("relative.ledger")
        ),
        Err(Error::InvalidReport)
    ));
}

#[test]
fn a_file_reply_must_match_the_requested_path_and_type() {
    for reply in [
        r#"{"type":"file","file":"/different/output"}"#,
        r#"{"type":"contacts","file":"/different/output"}"#,
        r#"{"type":"file"}"#,
        "not JSON",
    ] {
        let fake = exporting("printf 'fixture' > \"$output\"", 0);
        fs::write(fake.directory.join("hw fixture.reply"), reply).unwrap();
        assert!(matches!(
            fake.client().export(
                &Report::Journal,
                &ReportFilter::All,
                &fake.directory.join("output")
            ),
            Err(Error::InvalidResponse {
                command: "exportjournal"
            })
        ));
    }
}

// A file response must name the expected response type even when its path matches.
#[test]
fn a_reply_of_another_type_is_rejected_even_for_the_right_path() {
    let fake = exporting("printf fixture > \"$output\"", 0);
    let path = fake.directory.join("output");
    fs::write(
        fake.directory.join("hw fixture.reply"),
        serde_json::json!({"type":"contacts","file":path}).to_string(),
    )
    .unwrap();
    assert!(matches!(
        fake.client()
            .export(&Report::Journal, &ReportFilter::All, &path),
        Err(Error::InvalidResponse {
            command: "exportjournal"
        })
    ));
}

// A destination name remains one argument when it contains spaces, quotes or Unicode.
#[test]
fn an_unusual_output_name_is_passed_and_checked_without_shell_parsing() {
    let fake = exporting("printf fixture > \"$output\"", 0);
    let path = fake.directory.join("--résumé 'one'.ledger");
    fs::write(
        fake.directory.join("hw fixture.reply"),
        serde_json::json!({"type":"file","file":path}).to_string(),
    )
    .unwrap();
    fake.client()
        .export(&Report::Journal, &ReportFilter::All, &path)
        .unwrap();
    assert_eq!(fs::read_to_string(&path).unwrap(), "fixture");
}

#[test]
fn successful_json_does_not_replace_a_missing_or_nonregular_file() {
    for action in [":", "mkdir \"$output\"", "ln -s \"$0.reply\" \"$output\""] {
        let fake = exporting(action, 0);
        assert!(matches!(
            fake.client().export(
                &Report::Sheet,
                &ReportFilter::All,
                &fake.directory.join("output")
            ),
            Err(Error::InvalidResponse {
                command: "exportsheet"
            })
        ));
    }
}

#[test]
fn an_existing_dangling_symlink_is_refused_before_running_hw() {
    let fake = exporting("printf 'fixture' > \"$output\"", 0);
    let path = fake.directory.join("output");
    std::os::unix::fs::symlink(fake.directory.join("absent"), &path).unwrap();
    assert!(matches!(
        fake.client()
            .export(&Report::Journal, &ReportFilter::All, &path),
        Err(Error::InvalidReport)
    ));
    assert!(!fake.directory.join("hw fixture.args").exists());
    assert!(!fake.directory.join("absent").exists());
}

#[test]
fn a_file_created_by_a_failed_command_is_not_success() {
    let fake = exporting("printf 'partial' > \"$output\"", 2);
    assert!(matches!(
        fake.client().export(
            &Report::Journal,
            &ReportFilter::All,
            &fake.directory.join("output")
        ),
        Err(Error::Exit {
            command: "exportjournal",
            code: Some(2)
        })
    ));
}

#[test]
fn an_export_failure_keeps_backend_details_private() {
    let fake = exporting(":", 1);
    fs::write(
        fake.directory.join("hw fixture.reply"),
        r#"{"type":"error","error":"private output path"}"#,
    )
    .unwrap();
    let error = fake
        .client()
        .export(
            &Report::Sheet,
            &ReportFilter::All,
            &fake.directory.join("output"),
        )
        .unwrap_err();
    assert_eq!(error.to_string(), "hw exportsheet reported an error.");
}
