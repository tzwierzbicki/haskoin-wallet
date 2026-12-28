use std::sync::mpsc;

use hw_client::{Error, PortfolioRef, Reason, SyncControl, SyncEvent, SyncStep};

use super::{FakeHw, sync_support::syncing};

const SUCCESS: &str = include_str!("../fixtures/pending-sync.json");
const DECLINED: &str = include_str!("../fixtures/sync-events/events-declined.json");
const CANCELLED: &str = include_str!("../fixtures/sync-events/events-cancelled.json");
const QUESTIONS: &str = include_str!("../fixtures/sync-events/events-two-questions.jsonl");
const DECLINE_EVENTS: &str = include_str!("../fixtures/sync-events/events-declined.jsonl");
const CANCEL_EVENTS: &str = include_str!("../fixtures/sync-events/events-cancelled.jsonl");
const READ_REPLY: &str = "IFS= read -r answer <&3 || exit 91";
const REQUIRE_EOF: &str = "if IFS= read -r answer <&3; then exit 91; fi";

#[test]
fn events_and_stdout_are_drained_while_the_process_runs() {
    let fake = syncing(
        include_str!("../fixtures/sync-events/events-notice.jsonl"),
        READ_REPLY,
        "printf '%140000s' ' '",
        SUCCESS,
        0,
    );
    let (_send, control) = mpsc::channel();
    let mut notice = None;
    let mut health = None;
    let mut balances = Vec::new();
    let result = fake
        .client()
        .sync(&control, |event| match event {
            SyncEvent::Notice(text) => notice = Some(text),
            SyncEvent::Progress(progress) if progress.step == SyncStep::CheckingHealth => {
                health = Some((progress.network, progress.scope));
            }
            SyncEvent::Progress(progress)
                if matches!(progress.step, SyncStep::ReadingBalances { .. }) =>
            {
                balances.push((progress.network, progress.scope, progress.step));
            }
            _ => {}
        })
        .unwrap();

    assert_eq!(result.synced.len(), 2);
    assert_eq!(health, Some(("btc".to_owned(), None)));
    assert_eq!(
        balances,
        [
            (
                "btc".to_owned(),
                Some(PortfolioRef {
                    wallet: 0,
                    portfolio: 0
                }),
                SyncStep::ReadingBalances { done: 0, total: 1 }
            ),
            (
                "btc".to_owned(),
                Some(PortfolioRef {
                    wallet: 0,
                    portfolio: 0
                }),
                SyncStep::ReadingBalances { done: 1, total: 1 }
            ),
        ]
    );
    assert_eq!(
        notice.as_deref(),
        Some(
            "Other users of this computer can open the directory /home/example/.hw (mode 755), where hw keeps every address and balance of your portfolios. Make it yours alone with this command:\n  chmod 700 /home/example/.hw"
        )
    );
}

#[test]
fn only_the_open_question_can_receive_one_answer() {
    let fake = syncing(
        QUESTIONS,
        r#"
IFS= read -r answer <&3 || exit 91
case "$event" in
    '{"event":"question","id":1,'*) test "$answer" = '{"id":1,"answer":"yes"}' || exit 91 ;;
    '{"event":"question","id":2,'*) test "$answer" = '{"id":2,"answer":"yes"}' || exit 91 ;;
    *) exit 91 ;;
esac
"#,
        "",
        SUCCESS,
        0,
    );
    let (send, control) = mpsc::channel();
    send.send(SyncControl::Answer { id: 1, yes: false })
        .unwrap();
    let mut questions = Vec::new();
    let result = fake
        .client()
        .sync(&control, |event| {
            if let SyncEvent::Question(question) = event {
                send.send(SyncControl::Answer { id: 33, yes: false })
                    .unwrap();
                send.send(SyncControl::Answer {
                    id: question.id,
                    yes: true,
                })
                .unwrap();
                send.send(SyncControl::Answer {
                    id: question.id,
                    yes: false,
                })
                .unwrap();
                questions.push(question);
            }
        })
        .unwrap();

    assert_eq!(result.synced.len(), 2);
    assert_eq!(
        questions
            .iter()
            .map(|q| (q.id, q.discovered))
            .collect::<Vec<_>>(),
        [(1, 1000), (2, 2000)]
    );
    let first = &questions[0];
    assert_eq!(
        (first.wallet, first.portfolio, &*first.network),
        (0, 0, "btc")
    );
    assert_eq!(first.account_type, "bip44");
    assert_eq!(first.derivation, "/44'/0'/0'");
    assert!(!first.internal);
    assert_eq!(first.question, "Keep looking?");
    assert_eq!(
        first.context[0],
        "The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond."
    );
}

#[test]
fn declining_after_a_rebroadcast_keeps_the_sequence_and_reason() {
    let fake = syncing(
        include_str!("../fixtures/sync-events/events-declined-after-sending.jsonl"),
        r#"IFS= read -r answer <&3 && test "$answer" = '{"id":1,"answer":"no"}' || exit 91"#,
        "",
        include_str!("../fixtures/sync-events/events-declined-after-sending.json"),
        1,
    );
    let (send, control) = mpsc::channel();
    let mut order = Vec::new();
    let error = fake
        .client()
        .sync(&control, |event| match event {
            SyncEvent::Progress(progress) if progress.step == SyncStep::SendingAgain => {
                order.push(progress.network)
            }
            SyncEvent::Question(question) => {
                order.push(question.network);
                send.send(SyncControl::Answer {
                    id: question.id,
                    yes: false,
                })
                .unwrap();
            }
            _ => {}
        })
        .unwrap_err();
    assert_eq!(order, ["btc", "bch"]);
    assert_eq!(error.reason(), Some(Reason::Declined));
}

#[test]
fn closing_input_leaves_the_cancellation_result_from_hw() {
    let fake = syncing(CANCEL_EVENTS, REQUIRE_EOF, "", CANCELLED, 1);
    let (send, control) = mpsc::channel();
    let error = fake
        .client()
        .sync(&control, |event| {
            if let SyncEvent::Question(_) = event {
                send.send(SyncControl::CloseInput).unwrap();
            }
        })
        .unwrap_err();
    assert_eq!(error.reason(), Some(Reason::Cancelled));
}

#[test]
fn a_partial_sync_keeps_its_success_and_failure_after_the_event_stream() {
    let fake = syncing(
        include_str!("../fixtures/sync-events/events-partial-sync.jsonl"),
        READ_REPLY,
        "",
        include_str!("../fixtures/reasons/partial-sync.json"),
        1,
    );
    let (_send, control) = mpsc::channel();
    let mut networks = Vec::new();
    let result = fake
        .client()
        .sync(&control, |event| {
            if let SyncEvent::Progress(progress) = event
                && progress.step == SyncStep::CheckingHealth
            {
                networks.push(progress.network);
            }
        })
        .unwrap();
    assert_eq!(networks, ["btc", "bch"]);
    assert_eq!(result.synced[0].balance.total, 50_000);
    assert_eq!(result.failed[0].network(), "bch");
    assert_eq!(result.failed[0].reason(), Some(Reason::ServerDown));
}

#[test]
fn a_future_event_or_step_does_not_interrupt_sync() {
    let fake = syncing(
        r#"{"event":"heartbeat","future":17}
{"event":"progress","operation":"sync","network":"btc","step":"verifyingheaders"}
"#,
        READ_REPLY,
        "",
        SUCCESS,
        0,
    );
    let (_send, control) = mpsc::channel();
    let result = fake
        .client()
        .sync(&control, |_| panic!("Unknown event was forwarded"))
        .unwrap();
    assert_eq!(result.synced.len(), 2);
}

#[test]
fn an_unsupported_question_closes_input_without_showing_the_question() {
    for events in [
        DECLINE_EVENTS.replace("scanlimit", "futurekind"),
        DECLINE_EVENTS.replace(r#""id":1"#, r#""id":2"#),
        DECLINE_EVENTS.replace(r#"["yes","no"]"#, r#"["yes","no","always"]"#),
    ] {
        let fake = syncing(&events, REQUIRE_EOF, "", CANCELLED, 1);
        let (_send, control) = mpsc::channel();
        let error = fake
            .client()
            .sync(&control, |event| {
                assert!(!matches!(event, SyncEvent::Question(_)));
            })
            .unwrap_err();
        assert!(matches!(error, Error::InvalidResponse { command: "sync" }));
        assert_eq!(error.message(), None);
    }
}

#[test]
fn malformed_events_and_plain_stderr_produce_safe_errors() {
    let malformed = [
        "private process diagnostic\n",
        r#"{"event":"progress","operation":"sync","network":"btc","step":"readingcoins","wallet":0,"portfolio":0,"done":2,"total":1}
"#,
    ];
    for line in malformed {
        let fake = syncing(line, READ_REPLY, "", SUCCESS, 0);
        let (_send, control) = mpsc::channel();
        let error = fake
            .client()
            .sync(&control, |_| panic!("Invalid event was forwarded"))
            .unwrap_err();
        assert!(matches!(error, Error::InvalidResponse { command: "sync" }));
        assert_eq!(error.message(), None);
    }
}

#[test]
fn stop_signals_a_waiting_question_without_answering_it() {
    let fake = syncing(
        DECLINE_EVENTS,
        "IFS= read -r answer <&3; exit 91",
        "",
        DECLINED,
        1,
    );
    let (send, control) = mpsc::channel();
    let error = fake
        .client()
        .sync(&control, |event| {
            if let SyncEvent::Question(_) = event {
                send.send(SyncControl::Stop).unwrap();
            }
        })
        .unwrap_err();
    assert!(matches!(error, Error::Stopped));
}

#[test]
fn dropping_the_controls_stops_a_waiting_process() {
    let fake = FakeHw::new(
        r#"
printf '%s\n' '{"event":"progress","operation":"sync","network":"btc","step":"checkinghealth"}' >&2
IFS= read -r answer
exit 91
"#,
    );
    let (send, control) = mpsc::channel();
    let mut send = Some(send);
    let error = fake
        .client()
        .sync(&control, |_| {
            send.take();
        })
        .unwrap_err();
    assert!(matches!(error, Error::Stopped));
}

#[test]
fn a_child_that_ignores_sigterm_is_still_reaped_after_disconnect() {
    let fake = FakeHw::new(
        r#"
trap '' TERM
printf '%s\n' '{"event":"progress","operation":"sync","network":"btc","step":"checkinghealth"}' >&2
IFS= read -r answer
exit 91
"#,
    );
    let (send, control) = mpsc::channel();
    let mut send = Some(send);
    let error = fake
        .client()
        .sync(&control, |_| {
            send.take();
        })
        .unwrap_err();
    assert!(matches!(
        error,
        Error::Exit {
            command: "sync",
            code: None
        }
    ));
}

#[test]
fn an_external_sigterm_is_an_interruption() {
    let fake = FakeHw::new(r#"kill -TERM "$$""#);
    let (_send, control) = mpsc::channel();
    let error = fake.client().sync(&control, |_| {}).unwrap_err();
    assert!(matches!(
        error,
        Error::Exit {
            command: "sync",
            code: None
        }
    ));
}

#[test]
fn a_complete_answer_precedes_a_stop_that_arrived_too_late() {
    let fake = FakeHw::new(&format!(
        r#"
cat <<'RESULT'
{SUCCESS}RESULT
printf '%s\n' '{{"event":"notice","text":"The result has already been written."}}' >&2
IFS= read -r answer
exit 91
"#
    ));
    let (send, control) = mpsc::channel();
    let result = fake
        .client()
        .sync(&control, |event| {
            if matches!(event, SyncEvent::Notice(_)) {
                send.send(SyncControl::Stop).unwrap();
            }
        })
        .unwrap();
    assert_eq!(result.synced.len(), 2);
}
