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
use std::sync::Mutex;
use std::sync::atomic::AtomicUsize;
use std::sync::atomic::Ordering;
use std::sync::mpsc;
use std::time::Duration;

use elp_base_db::File;
use elp_base_db::FileId;
use elp_base_db::LineEndings;
use elp_base_db::RootQueryDb;
use elp_base_db::VfsPath;
use elp_base_db::assert_eq_expected;

use crate::Database;

#[test]
fn cancellation_during_source_construction_publishes_no_partial_pair() {
    let (started_tx, started_rx) = mpsc::channel();
    let (resume_tx, resume_rx) = mpsc::channel();
    let resume_rx = Mutex::new(resume_rx);
    let polls = Arc::new(AtomicUsize::new(usize::MAX));
    let observed = polls.clone();
    let mut db = Database::with_event_callback(move |event| match event.kind {
        salsa::EventKind::WillCheckCancellation
            if observed.load(Ordering::Acquire) != usize::MAX =>
        {
            if observed.fetch_add(1, Ordering::AcqRel) == 10 {
                started_tx.send(()).unwrap();
                resume_rx
                    .lock()
                    .unwrap()
                    .recv_timeout(Duration::from_secs(5))
                    .unwrap();
                observed.store(usize::MAX, Ordering::Release);
            }
        }
        salsa::EventKind::DidSetCancellationFlag
            if observed.load(Ordering::Acquire) != usize::MAX =>
        {
            let _ = resume_tx.send(());
        }
        _ => {}
    });
    let file_id = FileId::from_raw(0);
    let source: String = (0..40).map(|i| format!("f{i}() -> ok.\n")).collect();
    File::create(
        &db,
        file_id,
        VfsPath::new_virtual_path("/bare.erl".to_string()),
        Some((Arc::from(source), LineEndings::Unix)),
    );
    db.parse(file_id);
    polls.store(0, Ordering::Release);
    let snapshot = db.snapshot();
    let reader = std::thread::spawn(move || {
        salsa::Cancelled::catch(|| snapshot.file_form_list_with_source(file_id))
    });
    started_rx
        .recv_timeout(Duration::from_secs(5))
        .expect("source construction reached its cancellation polls");
    db.request_cancellation();
    assert!(
        reader.join().unwrap().is_err(),
        "cancelled construction is not a successful truncated pair"
    );
    let (list, map) = db.file_form_list_with_source(file_id);
    assert_eq_expected!(40, map.forms().count());
    assert_eq_expected!(40, list.function_clauses().count());
}
