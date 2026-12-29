//! Actions depend on the machine-readable reason. A path, server or other
//! user-supplied text in hw's explanation must never become GTK markup.

use crate::state::Problem;
use adw::prelude::*;
use hw_client::Reason;

pub fn title(problem: &Problem, fallback: &'static str) -> &'static str {
    match problem.reason() {
        Some(Reason::NotSetup) => "Set up hw in a terminal",
        Some(Reason::InvalidConfig) => "Check the hw configuration",
        Some(Reason::DatabaseBusy) => "The wallet database is busy",
        Some(Reason::DatabaseIncompatible) => "Incompatible wallet database",
        Some(Reason::DatabaseDamaged) => "Damaged wallet database",
        Some(Reason::UnknownPortfolio) => "Portfolio no longer available",
        Some(Reason::NotInPortfolio) => "Outside the selected portfolio",
        Some(Reason::HiddenNetwork) => "The network is hidden",
        Some(Reason::NoServer) => "No server configured",
        Some(Reason::SyncFirst) => "Sync before creating this statement",
        Some(Reason::ServerDown) => "Server unavailable",
        Some(Reason::ServerNotReady) => "Server not ready",
        Some(Reason::WrongNetwork) => "Check the server for this network",
        Some(Reason::OtherChain) => "The server is on a different chain",
        Some(Reason::Cancelled) => "Cancelled",
        Some(Reason::Declined) => "Declined",
        None if problem.missing_hw() => "Could not find hw",
        _ => fallback,
    }
}

pub fn page(problem: &Problem, fallback: &'static str) -> adw::StatusPage {
    let guidance = match problem.reason() {
        Some(Reason::NotSetup) => "After setup, select Refresh.",
        Some(Reason::InvalidConfig) => "Correct the configuration, then select Refresh.",
        Some(Reason::SyncFirst) => {
            "Close this preview, select Sync, then preview the statement again."
        }
        Some(Reason::DatabaseIncompatible) => "Use a version of hw that supports this database.",
        None if problem.missing_hw() => "Install hw or add it to PATH, then select Refresh.",
        Some(Reason::UnknownPortfolio) => "Choose a portfolio again. Refresh to reload the list.",
        Some(Reason::HiddenNetwork) => "Select Refresh to reload the visible networks.",
        _ => "",
    };
    let detail = super::wrapped(&problem.detail(), "body");
    detail.set_selectable(true);
    let body = adw::Clamp::builder()
        .maximum_size(520)
        .child(&detail)
        .build();
    let icon = match problem.reason() {
        Some(Reason::NotSetup | Reason::InvalidConfig) => "preferences-system-symbolic",
        Some(Reason::DatabaseBusy) => "appointment-soon-symbolic",
        Some(Reason::SyncFirst) => "view-refresh-symbolic",
        Some(Reason::Cancelled | Reason::Declined) => "dialog-information-symbolic",
        _ => "dialog-warning-symbolic",
    };
    adw::StatusPage::builder()
        .icon_name(icon)
        .title(title(problem, fallback))
        .description(guidance)
        .child(&body)
        .build()
}

pub fn show_details(parent: &adw::Banner, problem: &Problem) {
    let toolbar = adw::ToolbarView::new();
    toolbar.add_top_bar(&adw::HeaderBar::new());
    toolbar.set_content(Some(&page(problem, "Could not read the wallet")));
    adw::Dialog::builder()
        .title("Wallet details")
        .content_width(580)
        .content_height(460)
        .child(&toolbar)
        .build()
        .present(Some(parent));
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{init, labels, startup_problem};

    #[test]
    fn only_missing_configuration_offers_setup_even_when_the_explanations_match() {
        let missing = startup_problem(
            r#"{"type":"error","reason":"notsetup","error":"Configuration unavailable."}"#,
        );
        let invalid = startup_problem(
            r#"{"type":"error","reason":"invalidconfig","error":"Configuration unavailable."}"#,
        );
        assert_eq!(title(&missing, "Failed"), "Set up hw in a terminal");
        assert_eq!(title(&invalid, "Failed"), "Check the hw configuration");
    }

    #[test]
    fn a_database_in_use_is_distinct_from_damage_or_an_incompatible_version() {
        for (reply, expected) in [
            (
                include_str!("../../../hw-client/tests/fixtures/reasons/reason-databasebusy.json"),
                "The wallet database is busy",
            ),
            (
                include_str!(
                    "../../../hw-client/tests/fixtures/reasons/reason-databasedamaged.json"
                ),
                "Damaged wallet database",
            ),
            (
                include_str!(
                    "../../../hw-client/tests/fixtures/reasons/reason-databaseincompatible.json"
                ),
                "Incompatible wallet database",
            ),
        ] {
            assert_eq!(title(&startup_problem(reply), "Failed"), expected);
        }
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn an_unknown_reason_shows_the_literal_sentence_without_inferring_an_action() {
        init();
        let problem = startup_problem(
            r#"{"type":"error","reason":"future","error":"Run hw sync first <b>path & details</b>"}"#,
        );
        let view = page(&problem, "Could not read the wallet");
        assert_eq!(view.title(), "Could not read the wallet");
        assert!(view.description().unwrap_or_default().is_empty());
        assert!(
            labels(&view)
                .iter()
                .any(|s| s == "Run hw sync first <b>path & details</b>")
        );
    }
}
