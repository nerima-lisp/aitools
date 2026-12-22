-------------------- MODULE WriteCacheAndBgLifecycle --------------------
EXTENDS Naturals, TLC

\* Model-checks two concurrent/recovery protocols specified for aitools:
\* 1. Lock-scoped disk-view cache + crash-recovery protocol:
\*    - External writers may mutate disk whenever the workspace lock is free.
\*    - While a writer holds the workspace lock, its disk-view cache memoizes (content, hash) from 1 read,
\*      invalidating on commit/release so no stale read or guard bypass can occur.
\*    - A crash before or after the commit point leaves the dead writer's record in commit/ (pendingState).
\*      Startup recovery (RecoveryRun) may finish before that crash, so the next writer can take the lock
\*      with the record still pending. It settles the record (WriterSettlePending) before it reads the disk.
\*    - An edit made by a program other than aitools while a record is pending is outside this model.
\* 2. POSIX process-group background job (`bg`) lifecycle under leader exit, surviving descendants,
\*    and OS PID wraparound:
\*    - Preserves stopping surviving process-group descendants (-pid) after the leader writes bg/<id>.exit
\*      (POSIX guarantees numeric pid cannot be reused by the kernel while any member of pgid == pid lives),
\*      while preventing `bg status` or `bg stop` from treating a reused PID (different kernel start_time
\*      after full group exit) as running or signaling it.

CONSTANTS
  MaxVer,
  \* Environment assumption behind EventualRecovery: how often the lock may be released with the same record
  \* still pending. A holder does that when it dies before settling the record, cannot settle it (an I/O
  \* failure), or writes only the mktemp area, whose store never settles workspace records. Without a bound
  \* no protocol recovers: every holder could die before it settles. A release at the bound and one below it
  \* reach the same disk, lock and record states, so the bound restricts liveness only.
  MaxUnsettledReleases

VARIABLES
  diskVer,           \* Current version of target file on disk (1..MaxVer)
  lockHolder,        \* "none" | "writer"
  cacheVer,          \* 0 (empty) or cached diskVer held by writer's locked disk-view
  expectedVer,       \* Guard (--expect-hash) version held by writer (1..MaxVer)
  intentState,       \* "none" | "incomplete" | "complete": the record of the writer holding the lock
  intentTargetVer,   \* Version recorded in commit intent (0..MaxVer)
  pendingState,      \* "none" | "incomplete" | "complete": the record a dead writer left behind
  pendingTargetVer,  \* Version recorded in that record (0..MaxVer)
  unsettledReleases, \* Times the lock was released with that record still pending
  \* bg lifecycle variables:
  bgExitWritten,     \* TRUE once supervisor wrote bg/<id>.exit for leader exit
  bgRecordedStart,   \* Kernel start generation of leader recorded at bg start (1)
  bgDescendantAlive, \* TRUE while a non-leader child in pgid == pid remains alive
  osPidState,        \* "bg_leader" | "dead" | "reused_other_session"
  osPidStart,        \* Start generation of current process at numeric pid (0, 1, or 2)
  wrongSignalSent    \* TRUE if bg stop ever signaled "reused_other_session"

vars == <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
          bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

Init ==
  /\ diskVer = 1
  /\ lockHolder = "none"
  /\ cacheVer = 0
  /\ expectedVer \in 1..MaxVer
  /\ intentState = "none"
  /\ intentTargetVer = 0
  /\ pendingState = "none"
  /\ pendingTargetVer = 0
  /\ unsettledReleases = 0
  /\ bgExitWritten = FALSE
  /\ bgRecordedStart = 1
  /\ bgDescendantAlive \in {FALSE, TRUE}
  /\ osPidState = "bg_leader"
  /\ osPidStart = 1
  /\ wrongSignalSent = FALSE

ExternalWrite ==
  /\ lockHolder = "none"
  /\ pendingState = "none"
  /\ diskVer < MaxVer
  /\ diskVer' = diskVer + 1
  /\ UNCHANGED <<lockHolder, cacheVer, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterAcquireLock ==
  /\ lockHolder = "none"
  /\ lockHolder' = "writer"
  /\ cacheVer' = 0
  /\ UNCHANGED <<diskVer, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterSettlePending ==
  /\ lockHolder = "writer"
  /\ pendingState # "none"
  /\ diskVer' = IF pendingState = "complete" THEN pendingTargetVer ELSE diskVer
  /\ pendingState' = "none"
  /\ pendingTargetVer' = 0
  /\ unsettledReleases' = 0
  /\ UNCHANGED <<lockHolder, cacheVer, expectedVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

\* A live holder releases the lock without settling: settling failed, or it writes only the mktemp area.
WriterReleaseUnsettled ==
  /\ lockHolder = "writer"
  /\ pendingState # "none"
  /\ unsettledReleases < MaxUnsettledReleases
  /\ unsettledReleases' = unsettledReleases + 1
  /\ lockHolder' = "none"
  /\ UNCHANGED <<diskVer, cacheVer, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterPopulateCache ==
  /\ lockHolder = "writer"
  /\ pendingState = "none"
  /\ cacheVer = 0
  /\ cacheVer' = diskVer
  /\ UNCHANGED <<diskVer, lockHolder, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterGuardReject ==
  /\ lockHolder = "writer"
  /\ cacheVer # 0
  /\ cacheVer # expectedVer
  /\ cacheVer' = 0
  /\ lockHolder' = "none"
  /\ expectedVer' = diskVer
  /\ UNCHANGED <<diskVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterStageIncompleteIntent ==
  /\ lockHolder = "writer"
  /\ cacheVer # 0
  /\ cacheVer = expectedVer
  /\ intentState = "none"
  /\ diskVer < MaxVer
  /\ intentState' = "incomplete"
  /\ intentTargetVer' = cacheVer + 1
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterSealCompleteIntent ==
  /\ lockHolder = "writer"
  /\ intentState = "incomplete"
  /\ intentState' = "complete"
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterCompleteAndRelease ==
  /\ lockHolder = "writer"
  /\ intentState = "complete"
  /\ diskVer' = intentTargetVer
  /\ intentState' = "none"
  /\ intentTargetVer' = 0
  /\ cacheVer' = 0
  /\ lockHolder' = "none"
  /\ UNCHANGED <<expectedVer, pendingState, pendingTargetVer, unsettledReleases, bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterCrash ==
  /\ lockHolder = "writer"
  /\ pendingState # "none" => unsettledReleases < MaxUnsettledReleases
  /\ unsettledReleases' = IF pendingState # "none" THEN unsettledReleases + 1 ELSE 0
  /\ lockHolder' = "none"
  /\ cacheVer' = 0
  /\ pendingState' = IF intentState # "none" THEN intentState ELSE pendingState
  /\ pendingTargetVer' = IF intentState # "none" THEN intentTargetVer ELSE pendingTargetVer
  /\ intentState' = "none"
  /\ intentTargetVer' = 0
  /\ UNCHANGED <<diskVer, expectedVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

RecoveryRun ==
  /\ lockHolder = "none"
  /\ pendingState # "none"
  /\ IF pendingState = "complete"
       THEN /\ diskVer' = pendingTargetVer
       ELSE /\ diskVer' = diskVer
  /\ pendingState' = "none"
  /\ pendingTargetVer' = 0
  /\ unsettledReleases' = 0
  /\ cacheVer' = 0
  /\ UNCHANGED <<lockHolder, expectedVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

\* --- POSIX bg process-group transitions ---
BgLeaderExits ==
  /\ osPidState = "bg_leader"
  /\ osPidState' = "dead"
  /\ osPidStart' = 0
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, wrongSignalSent>>

BgDescendantExits ==
  /\ bgDescendantAlive
  /\ bgDescendantAlive' = FALSE
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart, osPidState, osPidStart, wrongSignalSent>>

BgSupervisorWritesExit ==
  /\ osPidState \in {"dead", "reused_other_session"}
  /\ ~bgExitWritten
  /\ bgExitWritten' = TRUE
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

\* POSIX kernel rule: numeric PID cannot be allocated to a new process while pgid == pid still has any live member
OsPidReused ==
  /\ osPidState = "dead"
  /\ ~bgDescendantAlive
  /\ osPidState' = "reused_other_session"
  /\ osPidStart' = 2
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, wrongSignalSent>>

\* Hardened POSIX group-alive predicate:
\* 1. If a process currently exists at numeric pid, its kernel start_time MUST equal bgRecordedStart
\*    (if start_time differs, the original group already died and the OS reused the PID -> NOT running).
\* 2. Group is running iff (~PidReused) /\ (osPidState = "bg_leader" \/ bgDescendantAlive).
PidReusedDetected ==
  /\ osPidState # "dead"
  /\ osPidStart # bgRecordedStart

BgConsideredRunning ==
  /\ ~PidReusedDetected
  /\ (osPidState = "bg_leader" \/ bgDescendantAlive)

BgStop ==
  /\ IF BgConsideredRunning
       THEN /\ wrongSignalSent' = (wrongSignalSent \/ (osPidState = "reused_other_session"))
            /\ osPidState' = IF osPidState = "bg_leader" THEN "dead" ELSE osPidState
            /\ osPidStart' = IF osPidState = "bg_leader" THEN 0 ELSE osPidStart
            /\ bgDescendantAlive' = FALSE
       ELSE /\ wrongSignalSent' = wrongSignalSent
            /\ UNCHANGED <<osPidState, osPidStart, bgDescendantAlive>>
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer, pendingState, pendingTargetVer, unsettledReleases,
                 bgExitWritten, bgRecordedStart>>

StutterAtCap ==
  /\ diskVer = MaxVer
  /\ lockHolder = "none"
  /\ pendingState = "none"
  /\ UNCHANGED vars

Next ==
  \/ ExternalWrite
  \/ WriterAcquireLock
  \/ WriterSettlePending
  \/ WriterReleaseUnsettled
  \/ WriterPopulateCache
  \/ WriterGuardReject
  \/ WriterStageIncompleteIntent
  \/ WriterSealCompleteIntent
  \/ WriterCompleteAndRelease
  \/ WriterCrash
  \/ RecoveryRun
  \/ BgLeaderExits
  \/ BgDescendantExits
  \/ BgSupervisorWritesExit
  \/ OsPidReused
  \/ BgStop
  \/ StutterAtCap

Fairness ==
  /\ WF_vars(RecoveryRun)
  /\ WF_vars(WriterSettlePending)
  /\ WF_vars(WriterCompleteAndRelease)
  /\ WF_vars(WriterGuardReject)

Spec == Init /\ [][Next]_vars /\ Fairness

InvCacheScopedToLock ==
  (lockHolder # "writer") => (cacheVer = 0)

InvCacheCoherentWithDisk ==
  (lockHolder = "writer" /\ cacheVer # 0) => (cacheVer = diskVer)

\* Rolling either record forward advances the disk by exactly the edit it holds. A writer that skipped
\* WriterSettlePending would advance diskVer under the pending record and break the second conjunct.
InvIntentGuarded ==
  /\ (intentState # "none") => (intentTargetVer = diskVer + 1)
  /\ (pendingState # "none") => (pendingTargetVer = diskVer + 1)

InvPendingSettledBeforeRead ==
  (lockHolder = "writer" /\ (cacheVer # 0 \/ intentState # "none")) => (pendingState = "none")

\* Safety Invariant 4: bg stop never signals a reused PID, while surviving descendants remain stoppable after .exit
InvNoPidReuseKill ==
  /\ ~wrongSignalSent
  /\ (osPidState = "reused_other_session" => ~BgConsideredRunning)
  /\ ((osPidState = "dead" /\ bgDescendantAlive) => BgConsideredRunning)

EventualRecovery ==
  []((pendingState # "none" /\ lockHolder = "none") => <>(pendingState = "none"))

=============================================================================
