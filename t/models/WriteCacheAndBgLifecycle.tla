-------------------- MODULE WriteCacheAndBgLifecycle --------------------
EXTENDS Naturals, TLC

\* Model-checks two concurrent/recovery protocols specified for aitools:
\* 1. Lock-scoped disk-view cache + crash-recovery protocol:
\*    - External writers may mutate disk whenever the workspace lock is free.
\*    - While a writer holds the workspace lock, its disk-view cache memoizes (content, hash) from 1 read,
\*      invalidating on commit/release so no stale read or guard bypass can occur.
\*    - Crash before vs after commit intent preserves atomicity under recover/k.
\* 2. POSIX process-group background job (`bg`) lifecycle under leader exit, surviving descendants,
\*    and OS PID wraparound:
\*    - Preserves stopping surviving process-group descendants (-pid) after the leader writes bg/<id>.exit
\*      (POSIX guarantees numeric pid cannot be reused by the kernel while any member of pgid == pid lives),
\*      while preventing `bg status` or `bg stop` from treating a reused PID (different kernel start_time
\*      after full group exit) as running or signaling it.

CONSTANTS MaxVer

VARIABLES
  diskVer,           \* Current version of target file on disk (1..MaxVer)
  lockHolder,        \* "none" | "writer"
  cacheVer,          \* 0 (empty) or cached diskVer held by writer's locked disk-view
  expectedVer,       \* Guard (--expect-hash) version held by writer (1..MaxVer)
  intentState,       \* "none" | "incomplete" | "complete"
  intentTargetVer,   \* Version recorded in commit intent (0..MaxVer)
  \* bg lifecycle variables:
  bgExitWritten,     \* TRUE once supervisor wrote bg/<id>.exit for leader exit
  bgRecordedStart,   \* Kernel start generation of leader recorded at bg start (1)
  bgDescendantAlive, \* TRUE while a non-leader child in pgid == pid remains alive
  osPidState,        \* "bg_leader" | "dead" | "reused_other_session"
  osPidStart,        \* Start generation of current process at numeric pid (0, 1, or 2)
  wrongSignalSent    \* TRUE if bg stop ever signaled "reused_other_session"

vars == <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer,
          bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

Init ==
  /\ diskVer = 1
  /\ lockHolder = "none"
  /\ cacheVer = 0
  /\ expectedVer \in 1..MaxVer
  /\ intentState = "none"
  /\ intentTargetVer = 0
  /\ bgExitWritten = FALSE
  /\ bgRecordedStart = 1
  /\ bgDescendantAlive \in {FALSE, TRUE}
  /\ osPidState = "bg_leader"
  /\ osPidStart = 1
  /\ wrongSignalSent = FALSE

ExternalWrite ==
  /\ lockHolder = "none"
  /\ intentState = "none"
  /\ diskVer < MaxVer
  /\ diskVer' = diskVer + 1
  /\ UNCHANGED <<lockHolder, cacheVer, expectedVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterAcquireLock ==
  /\ lockHolder = "none"
  /\ intentState = "none"
  /\ lockHolder' = "writer"
  /\ cacheVer' = 0
  /\ UNCHANGED <<diskVer, expectedVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterPopulateCache ==
  /\ lockHolder = "writer"
  /\ cacheVer = 0
  /\ cacheVer' = diskVer
  /\ UNCHANGED <<diskVer, lockHolder, expectedVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterGuardReject ==
  /\ lockHolder = "writer"
  /\ cacheVer # 0
  /\ cacheVer # expectedVer
  /\ cacheVer' = 0
  /\ lockHolder' = "none"
  /\ expectedVer' = diskVer
  /\ UNCHANGED <<diskVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterStageIncompleteIntent ==
  /\ lockHolder = "writer"
  /\ cacheVer # 0
  /\ cacheVer = expectedVer
  /\ intentState = "none"
  /\ diskVer < MaxVer
  /\ intentState' = "incomplete"
  /\ intentTargetVer' = cacheVer + 1
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterSealCompleteIntent ==
  /\ lockHolder = "writer"
  /\ intentState = "incomplete"
  /\ intentState' = "complete"
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterCompleteAndRelease ==
  /\ lockHolder = "writer"
  /\ intentState = "complete"
  /\ diskVer' = intentTargetVer
  /\ intentState' = "none"
  /\ intentTargetVer' = 0
  /\ cacheVer' = 0
  /\ lockHolder' = "none"
  /\ UNCHANGED <<expectedVer, bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

WriterCrash ==
  /\ lockHolder = "writer"
  /\ lockHolder' = "none"
  /\ cacheVer' = 0
  /\ UNCHANGED <<diskVer, expectedVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

RecoveryRun ==
  /\ lockHolder = "none"
  /\ intentState # "none"
  /\ IF intentState = "complete"
       THEN /\ diskVer' = intentTargetVer
       ELSE /\ diskVer' = diskVer
  /\ intentState' = "none"
  /\ intentTargetVer' = 0
  /\ cacheVer' = 0
  /\ UNCHANGED <<lockHolder, expectedVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

\* --- POSIX bg process-group transitions ---
BgLeaderExits ==
  /\ osPidState = "bg_leader"
  /\ osPidState' = "dead"
  /\ osPidStart' = 0
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart, bgDescendantAlive, wrongSignalSent>>

BgDescendantExits ==
  /\ bgDescendantAlive
  /\ bgDescendantAlive' = FALSE
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart, osPidState, osPidStart, wrongSignalSent>>

BgSupervisorWritesExit ==
  /\ osPidState \in {"dead", "reused_other_session"}
  /\ ~bgExitWritten
  /\ bgExitWritten' = TRUE
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer,
                 bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

\* POSIX kernel rule: numeric PID cannot be allocated to a new process while pgid == pid still has any live member
OsPidReused ==
  /\ osPidState = "dead"
  /\ ~bgDescendantAlive
  /\ osPidState' = "reused_other_session"
  /\ osPidStart' = 2
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer,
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
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer,
                 bgExitWritten, bgRecordedStart>>

StutterAtCap ==
  /\ diskVer = MaxVer
  /\ lockHolder = "none"
  /\ intentState = "none"
  /\ UNCHANGED vars

Next ==
  \/ ExternalWrite
  \/ WriterAcquireLock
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
  /\ WF_vars(WriterCompleteAndRelease)
  /\ WF_vars(WriterGuardReject)

Spec == Init /\ [][Next]_vars /\ Fairness

InvCacheScopedToLock ==
  (lockHolder # "writer") => (cacheVer = 0)

InvCacheCoherentWithDisk ==
  (lockHolder = "writer" /\ cacheVer # 0) => (cacheVer = diskVer)

InvIntentGuarded ==
  (intentState # "none") => (intentTargetVer = diskVer + 1)

\* Safety Invariant 4: bg stop never signals a reused PID, while surviving descendants remain stoppable after .exit
InvNoPidReuseKill ==
  /\ ~wrongSignalSent
  /\ (osPidState = "reused_other_session" => ~BgConsideredRunning)
  /\ ((osPidState = "dead" /\ bgDescendantAlive) => BgConsideredRunning)

EventualRecovery ==
  []((intentState # "none" /\ lockHolder = "none") => <>(intentState = "none"))

=============================================================================
