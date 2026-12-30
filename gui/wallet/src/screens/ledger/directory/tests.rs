use super::view;
use crate::test_support::{activity_links, contacts, directory_portfolio, labels, tags, widgets};
use adw::prelude::*;

// Contact tags should follow the name, before the address and network.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn editable_contact_tags_sit_directly_below_the_contact_name() {
    let (_, register) = view(contacts().into(), None, None);
    let pane = register.sheet.panes.sidebar().unwrap();
    let hero = widgets::<gtk::Box>(&pane)
        .into_iter()
        .find(|b| b.has_css_class("ledger-inspector-hero"))
        .unwrap();
    let section = hero.next_sibling().unwrap();
    assert!(section.has_css_class("inspector-tags"));
    assert_eq!(labels(&section), ["utilities", "Add tag"]);
    let info = labels(&section.next_sibling().unwrap());
    assert!(
        info.iter()
            .any(|text| text == "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU")
    );
    assert!(info.iter().any(|text| text == "Network"));
}

// Colour and locking should fit beside the name in the top section, leaving only deletion below.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn only_delete_tag_stays_in_the_footer() {
    let (page, register) = view(tags().into(), Some(&directory_portfolio()), None);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1100)
        .default_height(480)
        .build();
    window.present();
    gtk::test_widget_wait_for_draw(&window);
    let pane = register.sheet.panes.sidebar().unwrap();
    let sections = widgets::<gtk::Box>(&pane);
    let header = sections
        .iter()
        .find(|b| b.has_css_class("ledger-inspector-hero"))
        .unwrap();
    let swatches: Vec<_> = widgets::<gtk::ToggleButton>(header)
        .into_iter()
        .filter(|b| b.is_mapped())
        .map(|b| b.tooltip_text().unwrap())
        .collect();
    assert_eq!(
        swatches,
        ["None", "Red", "Green", "Yellow", "Blue", "Magenta", "Cyan"]
    );
    assert!(widgets::<gtk::Switch>(header)[0].is_mapped());
    assert!(header.width() <= pane.width());
    let footer = sections
        .iter()
        .find(|b| b.has_css_class("inspector-actions"))
        .unwrap();
    let actions: Vec<_> = widgets::<gtk::Button>(footer)
        .into_iter()
        .map(|b| b.label().unwrap())
        .collect();
    assert_eq!(actions, ["Delete tag"]);
    window.close();
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn the_address_book_works_without_a_portfolio_and_offers_no_ledger() {
    let (page, register) = view(contacts().into(), None, None);
    register
        .sheet
        .search
        .set_text("UTILITIES 1JCq bitcoin land");
    assert_eq!(register.sheet.selection.n_items(), 1);
    assert!(labels(&page).iter().any(|s| s == "No active portfolio."));
    assert!(activity_links(&page, "win.contact-activity").is_empty());
}

// An empty search should clear every action for the previously selected contact.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn an_empty_search_result_removes_the_old_address_and_its_actions() {
    let (page, register) = view(contacts().into(), Some(&directory_portfolio()), None);
    register.sheet.search.set_text("missing");
    assert!(register.selected().is_none());
    assert!(labels(&page).iter().any(|s| s == "0 of 1 contact"));
    assert!(
        !labels(&page)
            .iter()
            .any(|s| s == "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU")
    );
    assert!(activity_links(&page, "win.contact-activity").is_empty());
    let pane = register.sheet.panes.sidebar().unwrap();
    assert!(
        !widgets::<gtk::Button>(&pane)
            .iter()
            .any(|b| b.action_name().as_deref() == Some("win.edit"))
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn equally_named_contacts_keep_the_selected_address_on_refresh() {
    let mut rows = contacts();
    let mut other = rows[0].clone();
    other.address = "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ".into();
    rows.push(other);
    let (_page, old) = view(rows.clone().into(), Some(&directory_portfolio()), None);
    old.sheet.search.set_text("Landlord");
    old.sheet.selection.set_selected(1);
    rows.reverse();
    let (page, new) = view(rows.into(), Some(&directory_portfolio()), Some(old));
    assert_eq!(new.sheet.search.text(), "Landlord");
    let links = activity_links(&page, "win.contact-activity");
    assert_eq!(
        links,
        [("btc".into(), "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ".into())]
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_contact_held_in_another_portfolio_shows_that_wallet_and_path() {
    let mut rows = contacts();
    rows[0].own_address = Some(hw_client::ContactHolder {
        wallet: 4,
        portfolio: 7,
        account_type: "bip84".into(),
        path: "/1/3".into(),
    });
    let (page, register) = view(rows.into(), Some(&directory_portfolio()), None);
    register.mode.set_selected(3);
    let text = labels(&page);
    assert!(text.windows(6).any(|v| v
        == [
            "Wallet",
            "wallet4",
            "Portfolio",
            "portfolio7",
            "Path",
            "bip84/1/3"
        ]));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_tag_keeps_global_counts_but_links_only_to_synced_networks_in_the_active_portfolio() {
    let mut portfolio = directory_portfolio();
    portfolio.networks[0].synced = false;
    portfolio.networks[0].last_sync = None;
    let (page, register) = view(tags().into(), Some(&portfolio), None);
    register.sheet.search.set_text("UTIL");
    assert!(labels(&page).windows(7).any(|v| v
        == [
            "All wallets and portfolios",
            "Addresses",
            "0",
            "Contacts",
            "1",
            "Transactions",
            "0"
        ]));
    let links = activity_links(&page, "win.tag-activity");
    assert_eq!(links, [("bch".into(), "utilities".into())]);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_tag_that_locks_coins_can_also_be_unused() {
    let mut rows = tags();
    rows[1].contacts = 0;
    rows[1].color = Some("green".into());
    rows[1].locks_coins = true;
    let (_page, register) = view(rows.into(), None, None);
    register.mode.set_selected(1);
    assert_eq!(register.selected().unwrap().name, "utilities");
    register.mode.set_selected(2);
    register.sheet.search.set_text("util GREEN");
    assert_eq!(register.sheet.selection.n_items(), 1);
    assert_eq!(register.selected().unwrap().name, "utilities");
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_narrow_contact_list_hides_tags_but_keeps_the_network() {
    let (page, register) = view(contacts().into(), None, None);
    let header = register.sheet.table.first_child().unwrap();
    assert_eq!(labels(&header), ["Name", "Address", "Tags", "Network"]);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(590)
        .default_height(480)
        .build();
    window.present();
    gtk::test_widget_wait_for_draw(&window);
    let visible: Vec<_> = widgets::<gtk::Label>(&header)
        .into_iter()
        .filter(WidgetExt::is_mapped)
        .map(|l| l.text())
        .collect();
    assert_eq!(visible, ["Name", "Address", "Network"]);
    window.close();
}
