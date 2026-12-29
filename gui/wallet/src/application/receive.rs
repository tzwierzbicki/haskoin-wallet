//! Only a click in the address register may issue an address. Keep the
//! portfolio and network fixed through the write and the following read.

use super::{App, Effect, Message, Register, failure, ledger, read};
use gtk::prelude::WidgetExt;
use gtk::{gio, glib};
use hw_client::{Network, PortfolioScope};
use std::rc::Rc;

#[cfg(test)]
mod tests;

impl App {
    pub(super) fn connect_receive(
        self: &Rc<Self>,
        list: &ledger::addresses::Register,
        scope: PortfolioScope,
        network: &Network,
    ) {
        let app = Rc::downgrade(self);
        let name = network.network.clone();
        list.connect_create(self.client.clone(), &network.accounts, move |kind| {
            if let Some(app) = app.upgrade() {
                app.issue(scope, &name, kind);
            }
        });
    }

    fn issue(self: &Rc<Self>, scope: PortfolioScope, network: &str, kind: &str) {
        if self.saving.get() || !self.state.borrow().can_receive() {
            return;
        }
        let Effect::Load(request) = self.state.borrow_mut().update(Message::Refresh) else {
            return;
        };
        self.saving.set(true);
        self.notice.set_visible(false);
        self.update_controls();
        if let Some(Register::Addresses(list)) = self.register.borrow().as_ref() {
            list.clear_address();
        }

        let app = self.clone();
        let client = self.client.clone();
        let network = network.to_owned();
        let kind = kind.to_owned();
        glib::spawn_future_local(async move {
            let result = gio::spawn_blocking(move || client.receive(scope, &network, &kind)).await;
            // Refresh once, even after a lost reply. Never retry the write.
            let id = request.id();
            let loaded = read(request, app.client.clone()).await;
            let refreshed = loaded.is_ok();
            app.saving.set(false);
            app.dispatch(Message::Loaded(id, loaded));

            let register = app.register.borrow();
            let addresses = match register.as_ref() {
                Some(Register::Addresses(list)) => Some(list),
                _ => None,
            };
            let notice = match result {
                Ok(Ok(issued)) => {
                    if refreshed && addresses.is_some_and(|list| list.show_created(&issued)) {
                        return;
                    }
                    format!(
                        "Address created at {}. The list could not show it. Refresh before requesting another address.\n{}",
                        ledger::addresses::path(&issued),
                        issued.address
                    )
                }
                Ok(Err(error @ hw_client::Error::Command { .. })) => {
                    let problem = error.into();
                    let title = failure::title(&problem, "Could not create the address");
                    format!("{title}. {}", problem.detail())
                }
                _ => {
                    if let Some(list) = addresses {
                        list.reset_creation_filters();
                    }
                    "Could not confirm the new address. Check the receiving list before requesting another.".into()
                }
            };
            if let Some(list) = addresses {
                list.clear_address();
            }
            app.show_notice(&notice);
        });
    }
}
