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
\*    - A job whose bg/<id>.exit exists, or whose pid has another kernel start_time, is not running, and a
\*      `bg stop` that starts then sends no signal, even when descendants survive.
\*    - A `bg stop` that confirmed the leader at its start signals process group -pid until the group is
\*      empty, up to SIGKILL after --grace, even when the leader exits first. POSIX guarantees the kernel
\*      does not reuse a numeric pid while any member of pgid == pid lives; a reused pid is never signaled.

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
  stopPhase,         \* "idle" | "term" | "grace" | "kill" | "done" | "refused"
  stopSawLeader,     \* TRUE if no .exit existed and the leader was alive when bg stop started
  wrongSignalSent    \* TRUE if bg stop signaled "reused_other_session" or signaled without stopSawLeader

cacheVars == <<diskVer, lockHolder, cacheVer, expectedVer, intentState, intentTargetVer>>
stopVars == <<stopPhase, stopSawLeader, wrongSignalSent>>
bgVars == <<bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, stopVars>>
vars == <<cacheVars, bgVars>>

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
  /\ stopPhase = "idle"
  /\ stopSawLeader = FALSE
  /\ wrongSignalSent = FALSE

ExternalWrite ==
  /\ lockHolder = "none"
  /\ intentState = "none"
  /\ diskVer < MaxVer
  /\ diskVer' = diskVer + 1
  /\ UNCHANGED <<lockHolder, cacheVer, expectedVer, intentState, intentTargetVer, bgVars>>

WriterAcquireLock ==
  /\ lockHolder = "none"
  /\ intentState = "none"
  /\ lockHolder' = "writer"
  /\ cacheVer' = 0
  /\ UNCHANGED <<diskVer, expectedVer, intentState, intentTargetVer, bgVars>>

WriterPopulateCache ==
  /\ lockHolder = "writer"
  /\ cacheVer = 0
  /\ cacheVer' = diskVer
  /\ UNCHANGED <<diskVer, lockHolder, expectedVer, intentState, intentTargetVer, bgVars>>

WriterGuardReject ==
  /\ lockHolder = "writer"
  /\ cacheVer # 0
  /\ cacheVer # expectedVer
  /\ cacheVer' = 0
  /\ lockHolder' = "none"
  /\ expectedVer' = diskVer
  /\ UNCHANGED <<diskVer, intentState, intentTargetVer, bgVars>>

WriterStageIncompleteIntent ==
  /\ lockHolder = "writer"
  /\ cacheVer # 0
  /\ cacheVer = expectedVer
  /\ intentState = "none"
  /\ diskVer < MaxVer
  /\ intentState' = "incomplete"
  /\ intentTargetVer' = cacheVer + 1
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, bgVars>>

WriterSealCompleteIntent ==
  /\ lockHolder = "writer"
  /\ intentState = "incomplete"
  /\ intentState' = "complete"
  /\ UNCHANGED <<diskVer, lockHolder, cacheVer, expectedVer, intentTargetVer, bgVars>>

WriterCompleteAndRelease ==
  /\ lockHolder = "writer"
  /\ intentState = "complete"
  /\ diskVer' = intentTargetVer
  /\ intentState' = "none"
  /\ intentTargetVer' = 0
  /\ cacheVer' = 0
  /\ lockHolder' = "none"
  /\ UNCHANGED <<expectedVer, bgVars>>

WriterCrash ==
  /\ lockHolder = "writer"
  /\ lockHolder' = "none"
  /\ cacheVer' = 0
  /\ UNCHANGED <<diskVer, expectedVer, intentState, intentTargetVer, bgVars>>

RecoveryRun ==
  /\ lockHolder = "none"
  /\ intentState # "none"
  /\ IF intentState = "complete"
       THEN /\ diskVer' = intentTargetVer
       ELSE /\ diskVer' = diskVer
  /\ intentState' = "none"
  /\ intentTargetVer' = 0
  /\ cacheVer' = 0
  /\ UNCHANGED <<lockHolder, expectedVer, bgVars>>

\* --- POSIX bg process-group transitions ---
BgLeaderExits ==
  /\ osPidState = "bg_leader"
  /\ osPidState' = "dead"
  /\ osPidStart' = 0
  /\ UNCHANGED <<cacheVars, bgExitWritten, bgRecordedStart, bgDescendantAlive, stopVars>>

BgDescendantExits ==
  /\ bgDescendantAlive
  /\ bgDescendantAlive' = FALSE
  /\ UNCHANGED <<cacheVars, bgExitWritten, bgRecordedStart, osPidState, osPidStart, stopVars>>

BgSupervisorWritesExit ==
  /\ osPidState \in {"dead", "reused_other_session"}
  /\ ~bgExitWritten
  /\ bgExitWritten' = TRUE
  /\ UNCHANGED <<cacheVars, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, stopVars>>

\* POSIX kernel rule: numeric PID cannot be allocated to a new process while pgid == pid still has any live member
OsPidReused ==
  /\ osPidState = "dead"
  /\ ~bgDescendantAlive
  /\ osPidState' = "reused_other_session"
  /\ osPidStart' = 2
  /\ UNCHANGED <<cacheVars, bgExitWritten, bgRecordedStart, bgDescendantAlive, stopVars>>

\* A process exists at the numeric pid, but its kernel start_time is not the recorded one: the original
\* group is gone and the OS reused the pid.
PidReusedDetected ==
  /\ osPidState # "dead"
  /\ osPidStart # bgRecordedStart

\* `bg status` and the start of `bg stop`: no .exit exists and the leader is the recorded process.
BgConsideredRunning ==
  /\ ~bgExitWritten
  /\ osPidState = "bg_leader"
  /\ osPidStart = bgRecordedStart

\* The group still has a member, with or without its leader. bg stop asks this before each signal.
BgGroupRemains ==
  /\ ~PidReusedDetected
  /\ (osPidState = "bg_leader" \/ bgDescendantAlive)

BgSignalSent ==
  wrongSignalSent' = (wrongSignalSent \/ osPidState = "reused_other_session" \/ ~stopSawLeader)

BgStopStarts ==
  /\ stopPhase = "idle"
  /\ stopPhase' = IF BgConsideredRunning THEN "term" ELSE "refused"
  /\ stopSawLeader' = (~bgExitWritten /\ osPidState = "bg_leader")
  /\ UNCHANGED <<cacheVars, bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, wrongSignalSent>>

\* SIGTERM may be ignored: a member that obeys it takes BgLeaderExits or BgDescendantExits.
BgStopSendsTerm ==
  /\ stopPhase = "term"
  /\ stopPhase' = "grace"
  /\ IF BgGroupRemains THEN BgSignalSent ELSE UNCHANGED wrongSignalSent
  /\ UNCHANGED <<cacheVars, bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart, stopSawLeader>>

BgStopGraceEnds ==
  /\ stopPhase = "grace"
  /\ stopPhase' = IF BgGroupRemains THEN "kill" ELSE "done"
  /\ UNCHANGED <<cacheVars, bgExitWritten, bgRecordedStart, bgDescendantAlive, osPidState, osPidStart,
                 stopSawLeader, wrongSignalSent>>

BgStopSendsKill ==
  /\ stopPhase = "kill"
  /\ stopPhase' = "done"
  /\ IF BgGroupRemains
       THEN /\ BgSignalSent
            /\ osPidState' = "dead"
            /\ osPidStart' = 0
            /\ bgDescendantAlive' = FALSE
       ELSE UNCHANGED <<osPidState, osPidStart, bgDescendantAlive, wrongSignalSent>>
  /\ UNCHANGED <<cacheVars, bgExitWritten, bgRecordedStart, stopSawLeader>>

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
  \/ BgStopStarts
  \/ BgStopSendsTerm
  \/ BgStopGraceEnds
  \/ BgStopSendsKill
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

\* Safety Invariant 4: a job with .exit or another start_time is not running, bg stop signals neither a
\* reused pid nor a job it did not confirm at its start, and a confirmed stop ends with the group empty.
InvNoPidReuseKill ==
  /\ ~wrongSignalSent
  /\ ((bgExitWritten \/ osPidStart # bgRecordedStart) => ~BgConsideredRunning)
  /\ ((stopSawLeader /\ stopPhase = "done") => ~BgGroupRemains)

EventualRecovery ==
  []((intentState # "none" /\ lockHolder = "none") => <>(intentState = "none"))

=============================================================================
