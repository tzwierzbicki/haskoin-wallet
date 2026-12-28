//! Present the final answer of one sync. A network can fail after one of
//! its portfolios succeeded, so a failure never replaces a portfolio row.

mod progress;
mod run;
mod status;

pub use run::run;
pub use status::Status;

use super::{label, network_icon, wrapped};
use crate::format::network_name;
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::{SyncResult, SyncedPool};

pub(crate) enum Report {
    Complete,
    Info,
    Attention,
}

pub(crate) fn results(result: &SyncResult, notices: &[String]) -> (adw::Dialog, Report) {
    let (title, report) = if result.synced.is_empty() {
        ("No portfolios synced", Report::Attention)
    } else if !result.failed.is_empty() {
        ("Sync partially complete", Report::Attention)
    } else if !result.skipped.is_empty() {
        ("Sync finished with skipped networks", Report::Info)
    } else {
        ("Sync complete", Report::Complete)
    };
    let body = gtk::Box::new(Vertical, 0);
    for text in notices {
        body.append(&wrapped(text, "notice"));
    }
    for failure in &result.failed {
        let row = network_row(failure.network(), "Sync incomplete", "warning");
        detail(&row, failure.message());
        body.append(&row);
    }
    for pool in &result.synced {
        body.append(&synced(pool));
    }
    for network in &result.skipped {
        let row = network_row(network, "Skipped", "subtle");
        row.append(&wrapped("No server configured.", "subtle"));
        body.append(&row);
    }
    if result.contacts_held > 0 {
        let message = match result.contacts_held {
            1 => "One contact uses a wallet address. Review it in Contacts.".to_owned(),
            n => format!("{n} contacts use wallet addresses. Review them in Contacts."),
        };
        body.append(&wrapped(&message, "notice"));
    }

    (summary(title, &body), report)
}

fn summary(title: &str, body: &gtk::Box) -> adw::Dialog {
    let scroll = gtk::ScrolledWindow::builder()
        .focusable(true)
        .hscrollbar_policy(gtk::PolicyType::Never)
        .propagate_natural_height(true)
        .child(body)
        .build();
    // A window refresh can otherwise select the first failure message.
    scroll.connect_map(|scroll| {
        scroll.grab_focus();
    });
    let view = adw::ToolbarView::new();
    view.add_top_bar(&adw::HeaderBar::new());
    view.set_content(Some(&scroll));
    adw::Dialog::builder()
        .title(title)
        .content_width(600)
        .child(&view)
        .build()
}

fn network_row(network: &str, status: &str, style: &str) -> gtk::Box {
    let row = gtk::Box::new(Vertical, 7);
    row.add_css_class("portfolio-row");
    let header = gtk::Box::new(Horizontal, 10);
    let icon = gtk::Image::from_paintable(Some(&network_icon(network)));
    icon.set_pixel_size(22);
    header.append(&icon);
    let name = wrapped(network_name(network), "title-3");
    name.set_hexpand(true);
    header.append(&name);
    header.append(&label(status, style));
    row.append(&header);
    row
}

fn detail(row: &gtk::Box, text: &str) {
    let value = wrapped(text, "body");
    value.set_selectable(true);
    row.append(&value);
}

fn synced(pool: &SyncedPool) -> gtk::Box {
    let row = network_row(&pool.network, "Synced", "active-badge");
    row.append(&wrapped(
        &format!(
            "wallet{}  ·  portfolio{}  ·  Block {}",
            pool.wallet, pool.portfolio, pool.best_height
        ),
        "heading",
    ));
    let changes = [
        (
            pool.tx_updates,
            "transaction updated",
            "transactions updated",
        ),
        (pool.coin_updates, "coin updated", "coins updated"),
        (pool.discovered, "address found", "addresses found"),
        (
            pool.rebroadcast,
            "transaction sent again",
            "transactions sent again",
        ),
    ]
    .into_iter()
    .filter_map(|(n, one, many)| match n {
        0 => None,
        1 => Some(format!("1 {one}")),
        _ => Some(format!("{n} {many}")),
    })
    .collect::<Vec<_>>();
    if !changes.is_empty() {
        row.append(&wrapped(&changes.join("  ·  "), "subtle"));
    }
    if pool.conflicted > 0 {
        row.append(&wrapped(
            &format!("Pending transactions in conflict · {}", pool.conflicted),
            "warning",
        ));
    }
    for moved in &pool.locks_moved {
        detail(
            &row,
            &format!(
                "Lock moved from {:.8}:{} to {:.8}:{}",
                moved.from.txid, moved.from.index, moved.to.txid, moved.to.index
            ),
        );
    }
    if !pool.token_coins.is_empty() {
        row.append(&wrapped(
            &format!(
                "New coins with tokens · {}. hw cannot spend these coins.",
                pool.token_coins.len()
            ),
            "warning",
        ));
    }
    // A server can take a transaction without listing it. Never describe
    // that case as a rejection or suggest sending it again.
    for (status, issues) in [
        ("Not sent again", &pool.not_published),
        ("Sent again, not listed", &pool.not_listed),
    ] {
        for issue in issues {
            row.append(&wrapped(
                &format!("{status}  ·  {:.8}", issue.txid),
                "warning",
            ));
            detail(&row, issue.message());
        }
    }
    row
}

#[cfg(test)]
mod tests;
