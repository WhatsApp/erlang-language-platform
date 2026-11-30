/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::sync::Arc;
use std::sync::atomic::AtomicBool;
use std::sync::atomic::Ordering;
use std::time::Duration;
use std::time::Instant;

use elp_base_db::RootQueryDb;
use salsa::Cancelled;

use crate::Database;

#[salsa::input]
struct CancellationControl {
    #[returns(ref)]
    started: Arc<AtomicBool>,
}

#[salsa::tracked(returns(copy))]
fn wait_for_cancellation(db: &dyn RootQueryDb, control: CancellationControl) {
    control.started(db).store(true, Ordering::Release);
    let deadline = Instant::now() + Duration::from_secs(5);
    while Instant::now() < deadline {
        db.unwind_if_revision_cancelled();
        std::thread::yield_now();
    }
    panic!("owning database did not cancel the active query");
}

#[test]
fn owning_database_cancels_active_expanded_snapshot_queries() {
    let mut db = Database::default();
    let started = Arc::new(AtomicBool::new(false));
    let control = CancellationControl::new(&db, started.clone());
    let snapshot = db.snapshot();
    let reader =
        std::thread::spawn(move || Cancelled::catch(|| wait_for_cancellation(&snapshot, control)));
    let deadline = Instant::now() + Duration::from_secs(5);
    while !started.load(Ordering::Acquire) && Instant::now() < deadline {
        std::thread::yield_now();
    }
    assert!(
        started.load(Ordering::Acquire),
        "the control query actually started"
    );
    db.request_cancellation();
    assert!(
        reader.join().unwrap().is_err(),
        "cancellation is not a successful empty answer"
    );
}
