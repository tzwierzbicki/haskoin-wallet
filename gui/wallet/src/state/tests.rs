use super::*;
use crate::test_support::{directory_portfolio, support::FakeHw};

impl State {
    pub(super) fn load_fixture(&mut self, snapshot: Snapshot) -> Effect {
        if !self.reading() {
            self.update(Message::Refresh);
        }
        let request = self.load.as_ref().unwrap();
        let selection = snapshot
            .overview
            .portfolios
            .iter()
            .find(|p| p.active)
            .map(portfolio_key);
        self.update(Message::Loaded(
            request.id,
            Ok(Box::new(Loaded {
                source: None,
                snapshot,
                selection,
            })),
        ))
    }
}

#[test]
fn a_saved_fingerprint_selects_the_same_portfolio_after_the_wallet_is_renumbered() {
    let mut saved = directory_portfolio();
    saved.wallet = 7;
    saved.active = false;
    saved.networks.clear();
    let terminal = Portfolio {
        fingerprint: 0x4435aa1c,
        wallet: 1,
        ..directory_portfolio()
    };
    let fake = FakeHw::serving(&[]);
    let loaded = Requested::Overview
        .load(
            &fake.client(),
            Overview {
                unit: "sat".into(),
                networks: vec!["btc".into(), "bch".into()],
                offline_networks: Default::default(),
                portfolios: vec![terminal, saved],
            },
            Some((0xbc560f95, 2)),
        )
        .unwrap();
    let mut state = State::with_selection(Some((0xbc560f95, 2)));
    let Effect::Load(request) = state.update(Message::Refresh) else {
        panic!("Expected a portfolio read");
    };
    state.update(Message::Loaded(request.id(), Ok(loaded)));
    let selected = state.active().unwrap();
    assert_eq!(
        (selected.fingerprint, selected.wallet, selected.portfolio),
        (0xbc560f95, 7, 2)
    );
    assert!(!state.snapshot.as_ref().unwrap().overview.portfolios[0].active);
}

#[test]
fn a_deleted_saved_portfolio_does_not_select_the_reused_wallet_number() {
    let replacement = Portfolio {
        fingerprint: 0x4435aa1c,
        ..directory_portfolio()
    };
    let fake = FakeHw::serving(&[]);
    let loaded = Requested::Overview
        .load(
            &fake.client(),
            Overview {
                unit: "sat".into(),
                networks: vec!["btc".into(), "bch".into()],
                offline_networks: Default::default(),
                portfolios: vec![replacement],
            },
            Some((0xbc560f95, 2)),
        )
        .unwrap();
    assert_eq!(loaded.selection, Some((0xbc560f95, 2)));
    assert!(!loaded.snapshot.overview.portfolios[0].active);
}

#[test]
fn a_scoped_refusal_reloads_the_list_without_selecting_the_terminal_wallet() {
    let fake = crate::test_support::portfolio_missing_during_read();
    let loaded = Request {
        page: Requested::Network("btc".into(), Tab::Addresses),
        selection: Some((0xbc560f95, 2)),
        ..Request::overview()
    }
    .run(&fake.client())
    .unwrap();
    assert_eq!(loaded.selection, Some((0xbc560f95, 2)));
    let [other] = loaded.snapshot.overview.portfolios.as_slice() else {
        panic!("Expected a refreshed list containing only the second wallet");
    };
    assert_eq!(other.fingerprint, 0x4435aa1c);
    assert!(!other.active);
    assert!(matches!(loaded.snapshot.page, Page::Overview(..)));
}

#[test]
fn a_failed_selection_read_keeps_the_previous_page_and_selection() {
    let current = directory_portfolio();
    let alternate = Portfolio {
        active: false,
        portfolio: 3,
        ..directory_portfolio()
    };
    let choice = PortfolioScope::from(&alternate);
    let mut state = State::default();
    state.load_fixture(Snapshot {
        overview: Overview {
            unit: "sat".into(),
            networks: vec!["btc".into(), "bch".into()],
            offline_networks: Default::default(),
            portfolios: vec![current, alternate],
        },
        page: Page::Reports(Default::default()),
    });
    let Effect::Load(request) = state.update(Message::Select(choice)) else {
        panic!("Expected the new portfolio to load");
    };
    state.update(Message::Loaded(request.id(), Err("Read failed".into())));
    assert_eq!(state.selection(), Some((0xbc560f95, 2)));
    assert_eq!(state.active().unwrap().portfolio, 2);
    assert!(matches!(state.snapshot.unwrap().page, Page::Reports(_)));
}

#[test]
fn an_old_read_cannot_publish_when_a_new_selection_is_loading() {
    let current = directory_portfolio();
    let alternate = Portfolio {
        active: false,
        portfolio: 3,
        ..directory_portfolio()
    };
    let choice = PortfolioScope::from(&alternate);
    let overview = Overview {
        unit: "sat".into(),
        networks: vec!["btc".into(), "bch".into()],
        offline_networks: Default::default(),
        portfolios: vec![current, alternate],
    };
    let mut state = State::default();
    state.load_fixture(Snapshot {
        overview: overview.clone(),
        page: Page::Reports(Default::default()),
    });
    let Effect::Load(old) = state.update(Message::Refresh) else {
        panic!("Expected the previous page to refresh");
    };
    assert!(matches!(
        state.update(Message::Select(choice)),
        Effect::Load(_)
    ));
    assert!(matches!(
        state.update(Message::Loaded(
            old.id(),
            Ok(Box::new(Loaded {
                source: None,
                snapshot: Snapshot {
                    overview,
                    page: Page::Tags(Default::default())
                },
                selection: Some((0xbc560f95, 2)),
            })),
        )),
        Effect::None
    ));
    assert!(state.reading());
    assert!(matches!(state.snapshot.unwrap().page, Page::Reports(_)));
}

#[test]
fn an_offline_portfolio_can_receive_before_its_first_sync() {
    let mut portfolio = directory_portfolio();
    for network in &mut portfolio.networks {
        network.synced = false;
        network.last_sync = None;
    }
    let network = portfolio.networks[0].clone();
    let mut state = State::default();
    state.load_fixture(Snapshot {
        overview: Overview {
            networks: vec!["btc".into(), "bch".into()],
            offline_networks: ["btc".into(), "bch".into()].into(),
            unit: "sat".into(),
            portfolios: vec![portfolio],
        },
        page: Page::Addresses(network, Default::default(), TagLocks::default()),
    });
    assert!(state.can_receive());
}

#[test]
fn receive_waits_for_sync_and_its_followup_read_to_finish() {
    let snapshot = Snapshot {
        overview: Overview {
            unit: "sat".into(),
            networks: vec!["btc".into(), "bch".into()],
            offline_networks: Default::default(),
            portfolios: vec![directory_portfolio()],
        },
        page: Page::Addresses(
            crate::test_support::network(),
            Default::default(),
            TagLocks::default(),
        ),
    };
    let mut state = State::default();
    assert!(!state.can_receive());
    state.load_fixture(Snapshot {
        overview: snapshot.overview.clone(),
        page: Page::Addresses(
            crate::test_support::network(),
            Default::default(),
            TagLocks::default(),
        ),
    });
    assert!(state.begin_sync());
    assert!(!state.can_receive());
    state.update(Message::SyncFinished);
    assert!(!state.can_receive());
    state.load_fixture(snapshot);
    assert!(state.can_receive());
}

#[test]
fn sync_is_available_when_only_an_inactive_portfolio_has_a_server() {
    let mut active = crate::test_support::directory_portfolio();
    active.networks.retain(|n| n.network == "btc");
    let other = Portfolio {
        active: false,
        portfolio: 3,
        ..crate::test_support::directory_portfolio()
    };
    let mut state = State::default();
    state.load_fixture(Snapshot {
        overview: Overview {
            networks: vec!["btc".into(), "bch".into()],
            offline_networks: ["btc".into()].into(),
            unit: "sat".into(),
            portfolios: vec![active, other],
        },
        page: Page::Tags(Default::default()),
    });
    assert!(state.can_sync());
}

#[test]
fn sync_needs_at_least_one_portfolio_with_an_online_network() {
    for portfolios in [vec![], vec![crate::test_support::directory_portfolio()]] {
        let mut state = State::default();
        state.load_fixture(Snapshot {
            overview: Overview {
                networks: vec!["btc".into(), "bch".into()],
                offline_networks: ["btc".into(), "bch".into()].into(),
                unit: "sat".into(),
                portfolios,
            },
            page: Page::Tags(Default::default()),
        });
        assert!(!state.can_sync());
    }
}

#[test]
fn sync_can_start_again_after_the_current_page_is_refreshed() {
    let overview = Overview {
        unit: "sat".into(),
        networks: vec!["btc".into(), "bch".into()],
        offline_networks: Default::default(),
        portfolios: vec![crate::test_support::directory_portfolio()],
    };
    let mut state = State::default();
    state.load_fixture(Snapshot {
        overview: overview.clone(),
        page: Page::Reports(Default::default()),
    });
    assert!(state.begin_sync());
    assert!(!state.reading());
    assert!(!state.begin_sync());
    assert!(matches!(
        state.update(Message::SyncFinished),
        Effect::Load(Request {
            page: Requested::Reports,
            ..
        })
    ));
    assert!(!state.begin_sync());
    assert!(matches!(state.update(Message::SyncFinished), Effect::None));
    state.load_fixture(Snapshot {
        overview,
        page: Page::Reports(Default::default()),
    });
    assert!(state.begin_sync());
}

#[test]
fn a_read_pending_when_sync_finishes_is_repeated_with_its_original_filter() {
    let mut state = State::default();
    state.load_fixture(Snapshot {
        overview: Overview {
            unit: "sat".into(),
            networks: vec!["btc".into(), "bch".into()],
            offline_networks: Default::default(),
            portfolios: vec![crate::test_support::directory_portfolio()],
        },
        page: Page::Tags(Default::default()),
    });
    assert!(state.begin_sync());
    assert!(matches!(
        state.update(Message::Related(
            "btc".into(),
            Match::Tag("income".into(), Some("blue".into()))
        )),
        Effect::Load(Request {
            page: Requested::Network(..),
            ..
        })
    ));
    assert!(matches!(state.update(Message::SyncFinished), Effect::None));
    let id = state.load.as_ref().unwrap().id();
    let Effect::Load(Request {
        page: Requested::Network(network, tab),
        selection,
        ..
    }) = state.update(Message::Loaded(id, Err(CHANGED.into())))
    else {
        panic!("expected the pending ledger read to restart");
    };
    assert_eq!(selection, Some((0xbc560f95, 2)));
    assert_eq!(network, "btc");
    assert!(
        matches!(tab, Tab::Related(Match::Tag(tag, color)) if tag == "income" && color.as_deref() == Some("blue"))
    );
    assert!(state.error.is_none());
    assert!(matches!(state.snapshot.unwrap().page, Page::Tags(_)));
}

#[test]
fn sync_completion_invalidates_a_pending_monthly_read() {
    let mut state = State::default();
    state.load_fixture(Snapshot {
        overview: Overview {
            unit: "sat".into(),
            networks: vec!["btc".into(), "bch".into()],
            offline_networks: Default::default(),
            portfolios: vec![crate::test_support::directory_portfolio()],
        },
        page: Page::Overview(BTreeMap::new(), Ok(Activity::default())),
    });
    assert!(state.begin_sync());
    let cache = std::rc::Rc::downgrade(&state.monthly);
    state.update(Message::Reports);
    state.update(Message::SyncFinished);
    assert!(cache.upgrade().is_none());
}

#[test]
fn hiding_a_network_during_a_listing_reloads_the_overview_with_the_visible_networks() {
    let fake = crate::test_support::network_hidden_during_read();
    let snapshot = Request {
        page: Requested::Network("btc".into(), Tab::Addresses),
        selection: Some((0xbc560f95, 2)),
        ..Request::overview()
    }
    .run(&fake.client())
    .unwrap()
    .snapshot;
    assert!(matches!(snapshot.page, Page::Overview(..)));
    let networks = &snapshot.overview.portfolios[0].networks;
    assert_eq!(networks.len(), 1);
    assert_eq!(networks[0].network, "bch");
}

#[test]
fn cancelling_or_declining_keeps_the_last_view_without_a_warning() {
    let mut state = State::default();
    state.load_fixture(Snapshot {
        overview: Overview {
            networks: vec!["btc".into(), "bch".into()],
            offline_networks: Default::default(),
            unit: "sat".into(),
            portfolios: vec![],
        },
        page: Page::Tags(Default::default()),
    });
    for reply in [
        include_str!("../../../hw-client/tests/fixtures/reasons/reason-cancelled.json"),
        include_str!("../../../hw-client/tests/fixtures/reasons/reason-declined.json"),
    ] {
        state.update(Message::Refresh);
        let error = crate::test_support::startup_problem(reply);
        assert!(matches!(
            state.update(Message::Loaded(
                state.load.as_ref().unwrap().id(),
                Err(error)
            )),
            Effect::None
        ));
        assert!(!state.reading());
        assert!(state.error.is_none());
        assert!(matches!(
            state.snapshot.as_ref().unwrap().page,
            Page::Tags(_)
        ));
    }
}

#[test]
fn a_change_in_pending_payments_invalidates_the_whole_overview() {
    let fake = crate::test_support::support::pending_removed_during_read();
    let result = Request::overview().run(&fake.client());
    assert_eq!(
        result.err().map(|e| e.detail()).as_deref(),
        Some("Pending payments changed. Refresh to read them again.")
    );
}

#[test]
fn a_failed_refresh_keeps_the_last_successful_view() {
    let mut state = State::default();
    state.update(Message::Refresh);
    state.load_fixture(Snapshot {
        overview: Overview {
            networks: vec!["btc".into(), "bch".into()],
            offline_networks: Default::default(),
            unit: "bit".into(),
            portfolios: vec![],
        },
        page: Page::Overview(BTreeMap::new(), Ok(Activity::default())),
    });
    state.update(Message::Refresh);
    assert!(matches!(state.update(Message::Refresh), Effect::None));
    let effect = state.update(Message::Loaded(
        state.load.as_ref().unwrap().id(),
        Err("Read failed".into()),
    ));
    assert!(matches!(effect, Effect::None));
    assert_eq!(
        state.error.as_ref().map(Problem::detail).as_deref(),
        Some("Read failed")
    );
    assert!(!state.reading());
    assert_eq!(state.display_unit(), Unit::Bit);
    assert!(state.snapshot.unwrap().overview.portfolios.is_empty());
}

#[test]
fn a_posted_payment_is_never_opened_as_the_holder_of_a_coin() {
    let rows = crate::test_support::support::ledger_rows();
    assert_eq!(
        pending_position(
            &rows,
            "a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1"
        ),
        None
    );
}

#[test]
fn an_unsigned_holder_is_found_by_the_unsigned_hash() {
    let rows = crate::test_support::support::ledger_rows();
    assert_eq!(
        pending_position(
            &rows,
            "0000000000000000000000000000000000000000000000000000000000000007"
        ),
        Some(0)
    );
}

#[test]
fn a_signed_holder_is_found_by_the_transaction_id() {
    let mut rows = crate::test_support::support::ledger_rows();
    rows[0].pending.as_mut().unwrap().signed = true;
    rows[0].txid = Some("0000000000000000000000000000000000000000000000000000000000000008".into());
    rows.reverse();
    assert_eq!(
        pending_position(
            &rows,
            "0000000000000000000000000000000000000000000000000000000000000008"
        ),
        Some(3)
    );
}

// A surviving contact on another network must not replace a deleted contact.
#[test]
fn a_tag_source_never_opens_the_same_contact_address_on_another_network() {
    let contacts = crate::test_support::support::CONTACTS
        .replace(r#""btc""#, r#""btcreg""#)
        .replace(
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
            "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih",
        );
    let fake = FakeHw::serving(&[("contacts --json", &contacts, 0)]);
    let request = Requested::Source(
        "btctest4".into(),
        Source::Contact("mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih".into()),
    );
    let overview = Overview {
        unit: "sat".into(),
        networks: vec!["btcreg".into(), "btctest4".into()],
        offline_networks: Default::default(),
        portfolios: vec![],
    };
    assert_eq!(
        request
            .load(&fake.client(), overview, None)
            .err()
            .map(|e| e.detail())
            .as_deref(),
        Some("This contact is no longer in the address book. Refresh the wallet.")
    );
}
