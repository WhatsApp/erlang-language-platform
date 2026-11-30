# ELP daemon startup

Commands run with `--connect` (e.g. `elp lint --connect`) send their request
to a daemon that keeps the project loaded between runs. There is one daemon
per project and profile, reached through `daemon.sock` in its directory,
`<temp dir>/elp-daemon-<id>/`. A client that cannot connect spawns a daemon
(`elp daemon --daemonize`) and waits for it to listen.

Several clients can do this at the same time, so a lock decides which daemon
serves:

- A daemon takes an exclusive `flock` on `<daemon dir>.lock` as soon as it
  knows its project, before any expensive work, and holds it for its whole
  life. The lock file sits next to the directory rather than inside it, so
  that it outlives the directory and every daemon locks the same file.
- The holder recreates the directory, clearing whatever a daemon that did not
  exit cleanly left there, opens `daemon.log`, loads the project and listens.
  On exit it removes the directory, then releases the lock.
- A daemon that finds the lock taken exits with status 75 without touching the
  directory. Its client then waits for the holder to listen, replaying the
  holder's startup progress. If the lock becomes free before anyone listens
  (the holder was shutting down, or died), the client spawns a daemon again.
- Until it detaches, a daemon reports errors on its stderr, which the client
  reads; after that it writes to `daemon.log`.
- A client that connects to a daemon of another version asks it to stop, waits
  for its reply and for its socket to disappear, then starts over.

```mermaid
sequenceDiagram
    autonumber
    participant CA as Client A
    participant CB as Client B
    participant DA as Daemon A
    participant DB as Daemon B
    participant DL as dir.lock
    participant FS as Daemon dir
    Note over CA,CB: Both start on a cold project
    CA->>FS: connect daemon.sock
    FS-->>CA: fails
    CB->>FS: connect daemon.sock
    FS-->>CB: fails
    CA->>DA: spawn (stderr piped)
    CB->>DB: spawn (stderr piped)
    DA->>DL: try_lock: acquired (held for life)
    DB->>DL: try_lock: busy
    DB-->>CB: exit 75 (touches nothing)
    Note over CB: Waiting for the elp daemon started by another client...<br/>replays its startup progress
    DA->>FS: wipe and recreate dir, open daemon.log
    DA-->>CA: daemonize (stderr goes to daemon.log), exit 0
    DA->>FS: load project, bind daemon.sock
    CA->>FS: connect: ok
    CB->>FS: connect: ok (A's daemon)
    Note over CA,DB: If dir.lock is free before anyone listens:<br/>B (lost) spawns again with a fresh timeout,<br/>A (won) reports Daemon exited during startup
```
