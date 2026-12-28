//! Run the interactive sync and keep both of its output pipes drained.

use std::{
    io::{self, BufRead, BufReader, Read, Write},
    os::unix::process::{CommandExt, ExitStatusExt},
    process::{Child, ChildStdin, Command, ExitStatus, Stdio},
    sync::mpsc::{self, Receiver, RecvTimeoutError, TryRecvError},
    thread,
    time::{Duration, Instant},
};

use super::{SyncEvent, SyncResult, events::INVALID_EVENT};
use crate::{Client, Error};

const COMMAND: &str = "sync";
const POLL_INTERVAL: Duration = Duration::from_millis(20);
const STOP_GRACE: Duration = Duration::from_secs(2);

/// A message from the caller while sync runs.
pub enum SyncControl {
    Stop,
    Answer { id: u64, yes: bool },
    CloseInput,
}

impl Client {
    /// Run `hw sync --json --events` on a worker and emit events in order.
    /// Send an answer only after receiving its question. Dropping all control
    /// senders stops the child. The callback should return promptly.
    pub fn sync(
        &self,
        control: &Receiver<SyncControl>,
        mut emit: impl FnMut(SyncEvent),
    ) -> Result<SyncResult, Error> {
        thread::scope(|threads| {
            let mut child = SyncChild::new(
                Command::new(&self.executable)
                    .args([COMMAND, "--json", "--events"])
                    .stdin(Stdio::piped())
                    .stdout(Stdio::piped())
                    .stderr(Stdio::piped())
                    .process_group(0)
                    .spawn()
                    .map_err(process_error)?,
            );
            let mut protocol = Protocol {
                input: child.child.stdin.take(),
                ..Protocol::default()
            };
            let mut stdout = child.child.stdout.take().expect("piped stdout");
            let stderr = child.child.stderr.take().expect("piped stderr");
            let stdout_reader = thread::Builder::new()
                .spawn_scoped(threads, move || {
                    let mut bytes = Vec::new();
                    stdout.read_to_end(&mut bytes)?;
                    Ok::<_, io::Error>(bytes)
                })
                .map_err(process_error)?;
            let (send, events) = mpsc::channel();
            let stderr_reader = thread::Builder::new()
                .spawn_scoped(threads, move || read_events(BufReader::new(stderr), send))
                .map_err(process_error)?;

            let status = loop {
                if let Some(status) = child.try_wait().map_err(process_error)? {
                    break status;
                }
                while !child.is_stopping() {
                    match control.try_recv() {
                        Ok(SyncControl::Stop) | Err(TryRecvError::Disconnected) => {
                            child.stop().map_err(process_error)?;
                        }
                        Ok(SyncControl::CloseInput) => protocol.close_input(),
                        Ok(SyncControl::Answer { id, yes }) => protocol.answer(id, yes),
                        Err(TryRecvError::Empty) => break,
                    }
                }
                match events.recv_timeout(POLL_INTERVAL) {
                    Ok(event) => protocol.receive(event, !child.is_stopping(), &mut emit),
                    Err(RecvTimeoutError::Disconnected) => thread::sleep(POLL_INTERVAL),
                    Err(RecvTimeoutError::Timeout) => {}
                }
            };

            protocol.close_input();
            for event in events {
                protocol.receive(event, false, &mut emit);
            }
            stderr_reader.join().map_err(|_| reader_stopped())?;
            let stdout = stdout_reader
                .join()
                .map_err(|_| reader_stopped())?
                .map_err(process_error)?;
            if let Some(fault) = protocol.fault {
                // A crash report can include private wallet data. Log the
                // protocol failure without copying the child's stderr.
                let _ = writeln!(io::stderr(), "Invalid hw sync event stream. {fault}");
                return Err(fault);
            }
            finished(status, child.sent_sigterm, &stdout)
        })
    }
}

struct SyncChild {
    child: Child,
    stopping_since: Option<Instant>,
    sent_sigterm: bool,
    reaped: bool,
}

impl SyncChild {
    fn new(child: Child) -> Self {
        Self {
            child,
            stopping_since: None,
            sent_sigterm: false,
            reaped: false,
        }
    }

    fn is_stopping(&self) -> bool {
        self.stopping_since.is_some()
    }

    fn stop(&mut self) -> io::Result<()> {
        self.stopping_since = Some(Instant::now());
        self.sent_sigterm = self.signal(libc::SIGTERM)?;
        Ok(())
    }

    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        let status = self.child.try_wait()?;
        self.reaped = status.is_some();
        if !self.reaped
            && self
                .stopping_since
                .is_some_and(|time| time.elapsed() >= STOP_GRACE)
        {
            self.signal(libc::SIGKILL)?;
        }
        Ok(status)
    }

    fn signal(&self, signal: libc::c_int) -> io::Result<bool> {
        // SAFETY: The child starts a group with its own positive PID. Only
        // this worker can reap it. The group ID cannot be reused until then.
        debug_assert!(!self.reaped);
        let pid = self.child.id() as libc::pid_t;
        if unsafe { libc::killpg(pid, signal) } == 0 {
            return Ok(true);
        }
        let error = io::Error::last_os_error();
        if error.raw_os_error() == Some(libc::ESRCH) {
            Ok(false)
        } else {
            Err(error)
        }
    }
}

impl Drop for SyncChild {
    fn drop(&mut self) {
        if !self.reaped {
            let _ = self.signal(libc::SIGKILL);
            let _ = self.child.wait();
        }
    }
}

#[derive(Default)]
struct Protocol {
    input: Option<ChildStdin>,
    last_question: u64,
    pending_question: Option<u64>,
    fault: Option<Error>,
}

impl Protocol {
    fn close_input(&mut self) {
        self.input = None;
        self.pending_question = None;
    }

    fn fail(&mut self, error: Error) {
        self.fault.get_or_insert(error);
        self.close_input();
    }

    fn receive(
        &mut self,
        event: Result<SyncEvent, Error>,
        allow_questions: bool,
        emit: &mut impl FnMut(SyncEvent),
    ) {
        let event = match event {
            Ok(event) if self.fault.is_none() => event,
            Ok(_) => return,
            Err(error) => return self.fail(error),
        };
        if let SyncEvent::Question(question) = &event {
            if !allow_questions || self.input.is_none() {
                return;
            }
            if self.pending_question.is_some()
                || self.last_question.checked_add(1) != Some(question.id)
            {
                return self.fail(INVALID_EVENT);
            }
            self.last_question = question.id;
            self.pending_question = Some(question.id);
        }
        emit(event);
    }

    fn answer(&mut self, id: u64, yes: bool) {
        // A stale or unsolicited control message must never answer a question.
        if self.pending_question != Some(id) {
            return;
        }
        self.pending_question = None;
        if let Some(input) = &mut self.input {
            let answer = if yes { "yes" } else { "no" };
            let line = format!("{{\"id\":{id},\"answer\":\"{answer}\"}}\n");
            if let Err(error) = input.write_all(line.as_bytes()) {
                if error.kind() == io::ErrorKind::BrokenPipe {
                    self.close_input();
                } else {
                    self.fail(process_error(error));
                }
            }
        }
    }
}

fn read_events(mut stderr: impl BufRead, send: mpsc::Sender<Result<SyncEvent, Error>>) {
    let mut line = Vec::new();
    loop {
        line.clear();
        let event = match stderr.read_until(b'\n', &mut line) {
            Ok(0) => break,
            Ok(_) => SyncEvent::decode(&line),
            Err(error) => {
                let _ = send.send(Err(process_error(error)));
                break;
            }
        };
        if let Some(event) = event.transpose()
            && send.send(event).is_err()
        {
            break;
        }
    }
}

fn finished(status: ExitStatus, sent_sigterm: bool, stdout: &[u8]) -> Result<SyncResult, Error> {
    if !sent_sigterm || status.signal() != Some(libc::SIGTERM) {
        return SyncResult::decode(status.code(), stdout);
    }
    // If SIGTERM arrived after a complete answer, keep that outcome. An
    // empty or interrupted write cannot tell whether the sync committed.
    let result =
        SyncResult::decode(Some(0), stdout).or_else(|_| SyncResult::decode(Some(1), stdout));
    match result {
        Ok(_) | Err(Error::Command { .. }) => result,
        Err(_) => Err(Error::Stopped),
    }
}

fn process_error(error: io::Error) -> Error {
    Error::Process {
        command: COMMAND,
        kind: error.kind(),
    }
}

fn reader_stopped() -> Error {
    Error::Process {
        command: COMMAND,
        kind: io::ErrorKind::Other,
    }
}
