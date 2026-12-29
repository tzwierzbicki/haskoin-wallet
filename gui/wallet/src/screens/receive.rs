//! The two selectors only read. Creating an address always needs a separate
//! click, with the portfolio captured when the dialog opened.

#[cfg(test)]
mod tests;

use super::{copy_button, failure, label, qr, wrapped};
use crate::{format::network_name, state::Problem};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    gio, glib,
};
use hw_client::{Address, Client, Network, Portfolio, PortfolioScope, Reason};
use std::{cell::Cell, rc::Rc};

pub fn present(
    window: &adw::ApplicationWindow,
    client: Client,
    portfolio: &Portfolio,
    current: Option<&str>,
    refresh: impl FnOnce() + 'static,
) {
    let bar = adw::HeaderBar::new();
    let subtitle = format!("wallet{}  ·  {}", portfolio.wallet, portfolio.name);
    let title = adw::WindowTitle::new("Receive", &subtitle);
    bar.set_title_widget(Some(&title));
    let toolbar = adw::ToolbarView::new();
    toolbar.add_top_bar(&bar);
    let overlay = adw::ToastOverlay::new();
    overlay.set_child(Some(&toolbar));
    let dialog = adw::Dialog::builder()
        .title("Receive")
        .content_width(600)
        .content_height(414)
        .child(&overlay)
        .build();
    toolbar.set_content(Some(&waiting("Reading accounts…")));
    // A scanner can still read a second QR code through the modal shade.
    window.add_css_class("receiving");
    dialog.connect_closed(glib::clone!(
        #[weak]
        window,
        move |_| window.remove_css_class("receiving")
    ));
    dialog.present(Some(window));

    let scope = portfolio.into();
    let networks: Vec<_> = portfolio
        .networks
        .iter()
        .filter(|n| !n.accounts.is_empty())
        .cloned()
        .collect();
    let current = current.map(str::to_owned);
    let dialog = dialog.downgrade();
    glib::spawn_future_local(async move {
        let reader = client.clone();
        let defaults = gio::spawn_blocking(move || reader.receiving_defaults())
            .await
            .map_err(|_| Problem::Local("The wallet reader stopped."))
            .and_then(|result| result.map_err(Problem::from));
        let Some(dialog) = dialog.upgrade() else {
            return;
        };
        let (default_network, kind) = match defaults {
            Ok(defaults) => defaults,
            Err(error) => {
                toolbar.set_content(Some(&failure::page(&error, "Could not read accounts")));
                return;
            }
        };
        let selected = current.as_deref().unwrap_or(&default_network);
        let Some(index) = networks.iter().position(|n| n.network == selected) else {
            toolbar.set_content(Some(&super::status(
                "Network unavailable",
                "Close and refresh the wallet.",
                "dialog-warning-symbolic",
            )));
            return;
        };
        let form = Form::new(client, scope, networks, index, kind);
        form.attach(&dialog, &toolbar);
        let refresh = Cell::new(Some(refresh));
        dialog.connect_closed(move |_| {
            if form.refresh.get()
                && let Some(refresh) = refresh.take()
            {
                refresh();
            }
        });
    });
}

struct Form {
    client: Client,
    scope: PortfolioScope,
    networks: Vec<Network>,
    default_kind: String,
    network: gtk::DropDown,
    account: gtk::DropDown,
    result: adw::Bin,
    create: gtk::Button,
    reading: Cell<u64>,
    refresh: Cell<bool>,
}

impl Form {
    fn new(
        client: Client,
        scope: PortfolioScope,
        networks: Vec<Network>,
        index: usize,
        default_kind: String,
    ) -> Rc<Self> {
        let names: Vec<_> = networks.iter().map(|n| network_name(&n.network)).collect();
        let network = gtk::DropDown::from_strings(&names);
        network.set_selected(index as u32);
        network.set_sensitive(networks.len() > 1);
        let create = gtk::Button::builder()
            .label("Create new address")
            .css_classes(["suggested-action"])
            .halign(gtk::Align::End)
            .sensitive(false)
            .build();
        Rc::new(Self {
            client,
            scope,
            networks,
            default_kind,
            network,
            account: gtk::DropDown::from_strings(&[]),
            result: adw::Bin::new(),
            create,
            reading: Cell::new(0),
            refresh: Cell::new(false),
        })
    }

    fn attach(self: &Rc<Self>, dialog: &adw::Dialog, toolbar: &adw::ToolbarView) {
        let selectors = gtk::Box::new(Horizontal, 14);
        selectors.set_homogeneous(true);
        selectors.add_css_class("receive-choices");
        for (name, dropdown) in [("Network", &self.network), ("Account", &self.account)] {
            let field = gtk::Box::new(Vertical, 6);
            field.set_hexpand(true);
            field.append(&label(name, "heading"));
            dropdown.update_property(&[gtk::accessible::Property::Label(name)]);
            field.append(dropdown);
            selectors.append(&field);
        }
        toolbar.add_top_bar(&selectors);
        let scroll = gtk::ScrolledWindow::builder()
            .hscrollbar_policy(gtk::PolicyType::Never)
            .child(&self.result)
            .build();
        toolbar.set_content(Some(&scroll));
        let actions = gtk::Box::new(Horizontal, 0);
        actions.add_css_class("receive-actions");
        self.create.set_hexpand(true);
        actions.append(&self.create);
        toolbar.add_bottom_bar(&actions);

        self.choose_account();
        self.read();
        let changed = self.account.connect_selected_notify(glib::clone!(
            #[weak(rename_to = form)]
            self,
            move |_| form.read()
        ));
        self.network.connect_selected_notify(glib::clone!(
            #[weak(rename_to = form)]
            self,
            move |_| {
                form.account.block_signal(&changed);
                form.choose_account();
                form.account.unblock_signal(&changed);
                form.read();
            }
        ));
        self.create.connect_clicked(glib::clone!(
            #[weak(rename_to = form)]
            self,
            #[weak]
            dialog,
            move |_| form.issue(&dialog)
        ));
        if let Some(field) = [&self.network, &self.account]
            .into_iter()
            .find(|field| field.is_sensitive())
        {
            field.grab_focus();
        }
    }

    fn choose_account(&self) {
        let Some(n) = self.networks.get(self.network.selected() as usize) else {
            return;
        };
        let names: Vec<_> = n
            .accounts
            .iter()
            .map(|kind| match kind.as_str() {
                "bip44" => "Legacy (BIP44)",
                "bip84" => "Native SegWit (BIP84)",
                other => other,
            })
            .collect();
        self.account.set_model(Some(&gtk::StringList::new(&names)));
        let index = n
            .accounts
            .iter()
            .position(|k| k == &self.default_kind)
            .unwrap_or(0);
        self.account.set_selected(index as u32);
        self.account.set_sensitive(names.len() > 1);
    }

    fn selection(&self) -> Option<(String, String)> {
        let network = self.networks.get(self.network.selected() as usize)?;
        let kind = network.accounts.get(self.account.selected() as usize)?;
        Some((network.network.clone(), kind.clone()))
    }

    fn read(self: &Rc<Self>) {
        self.create.set_sensitive(false);
        self.create.set_visible(true);
        self.result.set_child(Some(&waiting("Reading address…")));
        let id = self.reading.get() + 1;
        self.reading.set(id);
        let Some((network, kind)) = self.selection() else {
            return;
        };
        let client = self.client.clone();
        let scope = self.scope;
        let weak = Rc::downgrade(self);
        glib::spawn_future_local(async move {
            let result =
                gio::spawn_blocking(move || client.latest_receiving(scope, &network, &kind))
                    .await
                    .map_err(|_| Problem::Local("The wallet reader stopped."))
                    .and_then(|result| result.map_err(Problem::from));
            let Some(form) = weak.upgrade().filter(|form| form.reading.get() == id) else {
                return;
            };
            match result {
                Ok(address) => {
                    let body = match address {
                        Some(a) => display("Latest address", &a),
                        None => message(
                            "No address yet",
                            "Create the first receiving address for this account.",
                        ),
                    };
                    form.result.set_child(Some(&body));
                    form.create.set_sensitive(true);
                }
                Err(problem) => form.failed(&problem, "Could not read the latest address"),
            }
        });
    }

    fn issue(self: &Rc<Self>, dialog: &adw::Dialog) {
        if !self.create.is_sensitive() || !self.create.is_visible() {
            return;
        }
        let Some((network, kind)) = self.selection() else {
            return;
        };
        self.create.set_sensitive(false);
        self.network.set_sensitive(false);
        self.account.set_sensitive(false);
        dialog.set_can_close(false);
        self.refresh.set(true);
        self.result.set_child(Some(&waiting("Creating address…")));
        let client = self.client.clone();
        let scope = self.scope;
        let form = self.clone();
        let dialog = dialog.clone();
        glib::spawn_future_local(async move {
            let result = gio::spawn_blocking(move || client.receive(scope, &network, &kind)).await;
            // Keep the exact answer even if another process has already
            // requested a later address. Never repeat an uncertain write.
            form.create.set_visible(false);
            match result {
                Ok(Ok(address)) => form.result.set_child(Some(&display("New address", &address))),
                Ok(Err(error @ hw_client::Error::Command { .. })) => {
                    form.failed(&error.into(), "Could not create the address")
                }
                _ => form.result.set_child(Some(&message(
                    "Could not confirm the new address",
                    "An address may have been created. Close and reopen Receive to check the latest address before requesting another.",
                ))),
            }
            dialog.set_can_close(true);
        });
    }

    fn failed(&self, problem: &Problem, fallback: &'static str) {
        if matches!(
            problem.reason(),
            Some(Reason::UnknownPortfolio | Reason::HiddenNetwork)
        ) {
            self.refresh.set(true);
        }
        self.result.set_child(Some(&message(
            failure::title(problem, fallback),
            &problem.detail(),
        )));
    }
}

fn waiting(text: &str) -> gtk::Box {
    let row = gtk::Box::new(Horizontal, 10);
    row.set_halign(gtk::Align::Center);
    row.append(&gtk::Spinner::builder().spinning(true).build());
    row.append(&label(text, "subtle"));
    row
}

fn message(title: &str, detail: &str) -> gtk::Box {
    let col = gtk::Box::new(Vertical, 8);
    col.add_css_class("receive-result");
    col.set_valign(gtk::Align::Center);
    for (text, class) in [(title, "title-3"), (detail, "subtle")] {
        let line = wrapped(text, class);
        line.set_xalign(0.5);
        line.set_justify(gtk::Justification::Center);
        col.append(&line);
    }
    col
}

fn display(title: &str, address: &Address) -> gtk::Box {
    let row = gtk::Box::new(Horizontal, 18);
    row.add_css_class("receive-result");
    row.set_valign(gtk::Align::Center);
    row.append(&qr::address(&address.address));
    let col = gtk::Box::new(Vertical, 9);
    col.set_valign(gtk::Align::Center);
    col.set_hexpand(true);
    col.append(&label(title, "heading"));
    let text = wrapped(&address.address, "receive-address");
    text.set_selectable(true);
    col.append(&text);
    let (usage, _) = super::ledger::addresses::status(address);
    col.append(&label(
        &format!("{}  ·  {usage}", address.derivation),
        "subtle",
    ));
    if !address.label.is_empty() {
        col.append(&super::flexible(&address.label, "subtle"));
    }
    let copy = copy_button("address", &address.address);
    copy.set_child(Some(
        &adw::ButtonContent::builder()
            .label("Copy address")
            .icon_name("edit-copy-symbolic")
            .build(),
    ));
    copy.set_halign(gtk::Align::Start);
    col.append(&copy);
    row.append(&col);
    row
}
