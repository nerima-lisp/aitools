---------------------------- MODULE Supervision ----------------------------
\* One supervised background job after registration. The ledger is written only
\* while the lock is free. "pinned" means the leader has not been reaped.
EXTENDS TLC
CONSTANT Deferred, Blocking, Guard
VARIABLES led, child, desc, pinned, seen, sent, free, caller, misfire, ext, everdesc
vars == <<led,child,desc,pinned,seen,sent,free,caller,misfire,ext,everdesc>>
Init == /\ led = "queued" /\ child = "none" /\ desc = FALSE /\ pinned = FALSE
        /\ seen = FALSE /\ sent = "no" /\ free = TRUE /\ caller = "none"
        /\ misfire = FALSE /\ ext = FALSE /\ everdesc = FALSE
Term == {"cancelled","expired","exited"}
\* Environment.
Lock == free' = ~free /\ UNCHANGED <<led,child,desc,pinned,seen,sent,caller,misfire,ext,everdesc>>
Fork == /\ child = "live" /\ ~everdesc /\ desc' = TRUE /\ everdesc' = TRUE
        /\ UNCHANGED <<led,child,pinned,seen,sent,free,caller,misfire,ext>>
ChildEnd == /\ child = "live" /\ child' = "dead"
            /\ UNCHANGED <<led,desc,pinned,seen,sent,free,caller,misfire,ext,everdesc>>
DescEnd == /\ desc /\ desc' = FALSE
           /\ UNCHANGED <<led,child,pinned,seen,sent,free,caller,misfire,ext,everdesc>>
Signal == /\ ~ext /\ caller = "none" /\ ext' = TRUE
          /\ UNCHANGED <<led,child,desc,pinned,seen,sent,free,caller,misfire,everdesc>>
Cancel == /\ free /\ led \in {"queued","running"}
          /\ led' = IF led = "queued" THEN "cancelled" ELSE "stopping"
          /\ UNCHANGED <<child,desc,pinned,seen,sent,free,caller,misfire,ext,everdesc>>
\* Supervisor.
Launch == /\ free /\ led = "queued" /\ ~ext /\ led' = "running" /\ child' = "live" /\ pinned' = TRUE
          /\ UNCHANGED <<desc,seen,sent,free,caller,misfire,ext,everdesc>>
Expire == /\ free /\ led = "queued" /\ led' = "expired"
          /\ UNCHANGED <<child,desc,pinned,seen,sent,free,caller,misfire,ext,everdesc>>
Abort == /\ free /\ led = "queued" /\ ext /\ led' = "cancelled"
         /\ UNCHANGED <<child,desc,pinned,seen,sent,free,caller,misfire,ext,everdesc>>
Observe == /\ child = "dead" /\ ~seen /\ (Blocking => free) /\ seen' = TRUE
           /\ pinned' = Deferred
           /\ UNCHANGED <<led,child,desc,sent,free,caller,misfire,ext,everdesc>>
Alive == child = "live" \/ desc
SigTerm == /\ sent = "no" /\ child # "none" /\ ((led = "stopping" /\ free) \/ ext)
           /\ (Guard => pinned)
           /\ sent' = "term" /\ misfire' = (misfire \/ ~pinned)
           /\ UNCHANGED <<led,child,desc,pinned,seen,free,caller,ext,everdesc>>
SigKill == /\ sent = "term" /\ led = "stopping" /\ (Guard => pinned) /\ (Blocking => free)
           /\ sent' = "kill" /\ child' = "dead" /\ desc' = FALSE
           /\ misfire' = (misfire \/ ~pinned)
           /\ UNCHANGED <<led,pinned,seen,free,caller,ext,everdesc>>
Reap == /\ seen /\ ~desc /\ pinned /\ pinned' = FALSE
        /\ UNCHANGED <<led,child,desc,seen,sent,free,caller,misfire,ext,everdesc>>
Commit == /\ free /\ seen /\ ~desc /\ ~pinned /\ led \in {"running","stopping"}
          /\ led' = IF led = "running" THEN "exited" ELSE "cancelled"
          /\ UNCHANGED <<child,desc,pinned,seen,sent,free,caller,misfire,ext,everdesc>>
Return == /\ caller = "none"
          /\ \/ led \in Term /\ caller' = IF seen THEN "result" ELSE "notstarted"
             \/ seen /\ ~desc /\ ~pinned /\ ext /\ ~free /\ caller' = "result"
          /\ UNCHANGED <<led,child,desc,pinned,seen,sent,free,misfire,ext,everdesc>>
Sup == Launch \/ Expire \/ Abort \/ Observe \/ SigTerm \/ SigKill \/ Reap \/ Commit \/ Return
\* Once the supervisor returns it takes no further step.
Next == Lock \/ Fork \/ ChildEnd \/ DescEnd \/ Signal \/ Cancel \/ (caller = "none" /\ Sup)
RObserve == caller = "none" /\ Observe
RSigKill == caller = "none" /\ SigKill
RReap == caller = "none" /\ Reap
RReturn == caller = "none" /\ Return
RSigTerm == caller = "none" /\ SigTerm
RCommit == caller = "none" /\ Commit
Spec == /\ Init /\ [][Next]_vars
        /\ WF_vars(RObserve) /\ WF_vars(RSigKill) /\ WF_vars(RReap) /\ WF_vars(RReturn)
        /\ SF_vars(RSigTerm) /\ SF_vars(RCommit)
Safe == /\ ~misfire
        /\ (led \in {"exited","cancelled"} /\ child # "none") => (child = "dead" /\ ~desc)
        /\ (caller = "result") => seen
        /\ (caller = "notstarted") => child = "none"
\* KILL needs no lock: with the lock held forever the group still ends.
StopEnds == (led = "stopping" /\ sent = "term") ~> ~Alive
\* A cancel that is visible often enough ends the group.
CancelEnds == []<>free => (led = "stopping" ~> ~Alive)
\* The end is observed even if the lock is never released.
Seen == (child = "dead") ~> seen
Returns == (seen /\ ~desc /\ ext) ~> (caller # "none")
=============================================================================
