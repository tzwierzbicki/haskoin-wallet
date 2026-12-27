use super::{funding_portfolio, other_inputs, outputs};
use crate::test_support::support::ledger_rows;

#[test]
fn an_internal_destination_precedes_larger_change() {
    let rows = ledger_rows();
    let mut transfer = rows[0].clone();
    transfer.direction = "internal".into();
    transfer.amount = -1000;
    transfer.other_outputs.clear();
    let change = transfer.own_outputs.values_mut().next().unwrap();
    change.value = 40_000;
    change.change = Some(true);
    let mut destination = rows[3].own_outputs.clone();
    let payment = destination.values_mut().next().unwrap();
    payment.value = 9000;
    payment.change = Some(false);
    transfer.own_outputs.extend(destination);
    let groups: Vec<_> = outputs(&transfer)
        .iter()
        .map(|o| (o.group.heading(), *o.total))
        .collect();
    assert_eq!(groups, [("Destination", 9000), ("Change", 40_000)]);
}

#[test]
fn a_single_destination_on_a_change_path_is_still_the_destination() {
    let mut rows = ledger_rows();
    let transfer = &mut rows[0];
    transfer.direction = "internal".into();
    transfer.amount = -1000;
    transfer.other_outputs.clear();
    let output = transfer.own_outputs.values_mut().next().unwrap();
    // 50,000 sat input less the 1,000 sat fee.
    output.value = 49_000;
    output.change = Some(false);
    let ordered = outputs(transfer);
    assert_eq!(ordered[0].own.unwrap().path, "/1/0");
    assert_eq!(ordered[0].group.heading(), "Destination");
}

#[test]
fn an_own_output_without_a_role_is_neither_a_recipient_nor_change() {
    let rows = ledger_rows();
    let groups: Vec<_> = outputs(&rows[0])
        .iter()
        .map(|o| o.group.heading())
        .collect();
    assert_eq!(groups, ["Recipients", "To this portfolio"]);
}

#[test]
fn a_mixed_payment_never_names_one_portfolio_as_its_source() {
    let rows = ledger_rows();
    let mut tx = rows[3].clone();
    tx.nonstandard_inputs.clear();
    tx.other_portfolios.clone_from(&rows[1].other_portfolios);
    tx.other_inputs
        .insert("17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo".into(), 1_000);
    tx.other_inputs
        .insert("1BoatSLRHtKNngkdXEeobR76b53LETtpyT".into(), 49_000);
    assert_eq!(funding_portfolio(&tx), None);
}

#[test]
fn another_portfolio_precedes_larger_external_inputs() {
    let mut rows = ledger_rows();
    let tx = &mut rows[1];
    tx.other_inputs
        .insert("17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo".into(), 1000);
    let amounts: Vec<_> = other_inputs(tx)
        .iter()
        .map(|(_, amount)| **amount)
        .collect();
    assert_eq!(amounts, [1000, 6000]);
}
