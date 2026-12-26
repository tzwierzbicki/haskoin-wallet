//! Sum the visible portfolio movements. Each signed amount from hw already
//! includes any fee the portfolio paid. Running balances belong to all rows.

use hw_client::Transaction;

#[derive(Default)]
pub(super) struct Totals {
    pub(super) posted: Movements,
    pub(super) pending: Movements,
    pub(super) excluded: usize,
}

#[derive(Default)]
pub(super) struct Movements {
    pub(super) count: usize,
    pub(super) incoming: u128,
    pub(super) outgoing: u128,
}

impl Totals {
    pub(super) fn add(&mut self, tx: &Transaction) {
        if tx.dead {
            self.excluded += 1;
            return;
        }
        let movements = if tx.pending.is_some() {
            &mut self.pending
        } else {
            &mut self.posted
        };
        movements.count += 1;
        let amount = u128::from(tx.amount.unsigned_abs());
        if tx.amount < 0 {
            movements.outgoing += amount;
        } else {
            movements.incoming += amount;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::Totals;
    use crate::test_support::support::ledger_rows;

    #[test]
    fn a_replaced_payment_and_a_pending_replacement_do_not_inflate_posted_totals() {
        let mut totals = Totals::default();
        for tx in ledger_rows() {
            totals.add(&tx);
        }
        assert_eq!(totals.posted.count, 2);
        assert_eq!(totals.posted.incoming, 50_000);
        // 40,000 paid + 1,000 fee.
        assert_eq!(totals.posted.outgoing, 41_000);
        assert_eq!(totals.pending.count, 1);
        assert_eq!(totals.pending.outgoing, 41_000);
        assert_eq!(totals.excluded, 1);
    }

    #[test]
    fn an_unconfirmed_internal_transfer_counts_only_its_fee_as_outgoing() {
        let mut rows = ledger_rows();
        let tx = &mut rows[1];
        tx.confirmations = 0;
        tx.direction = "internal".into();
        tx.amount = -1000;
        let mut totals = Totals::default();
        totals.add(tx);
        assert_eq!(totals.posted.outgoing, 1000);
        assert_eq!(totals.posted.incoming, 0);
    }

    #[test]
    fn an_online_payment_stays_pending_until_it_appears_in_history() {
        let mut rows = ledger_rows();
        let tx = &mut rows[0];
        let pending = tx.pending.as_mut().unwrap();
        pending.conflicted = false;
        pending.signed = true;
        pending.online = true;
        let mut totals = Totals::default();
        totals.add(tx);
        assert_eq!(totals.pending.outgoing, 41_000);
        assert_eq!(totals.posted.count, 0);
    }

    #[test]
    fn a_zero_amount_still_counts_as_a_transaction() {
        let mut rows = ledger_rows();
        rows[1].amount = 0;
        let mut totals = Totals::default();
        totals.add(&rows[1]);
        assert_eq!(totals.posted.count, 1);
        assert_eq!(totals.posted.incoming, 0);
        assert_eq!(totals.posted.outgoing, 0);
    }

    #[test]
    fn outgoing_amounts_can_add_up_to_more_than_64_bits() {
        let mut rows = ledger_rows();
        rows[1].amount = i64::MIN;
        rows[3].amount = i64::MIN;
        let mut totals = Totals::default();
        totals.add(&rows[1]);
        totals.add(&rows[3]);
        // 2 × 9,223,372,036,854,775,808 sat.
        assert_eq!(totals.posted.outgoing, 18_446_744_073_709_551_616);
    }
}
