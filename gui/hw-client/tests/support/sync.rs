use super::FakeHw;

pub fn syncing(
    events: &str,
    at_question: &str,
    before_stdout: &str,
    result: &str,
    code: i32,
) -> FakeHw {
    FakeHw::new(&format!(
        r#"
test "$*" = 'sync --json --events' || exit 91
exec 3<&0
while IFS= read -r event; do
    printf '%s\n' "$event" >&2
    case "$event" in
        '{{"event":"question",'*) {at_question} ;;
    esac
done <<'EVENTS'
{events}EVENTS
{before_stdout}
cat <<'RESULT'
{result}RESULT
exit {code}
"#
    ))
}
