------------------------------ MODULE Jobs ------------------------------
EXTENDS Integers, FiniteSets, TLC
CONSTANT Capacity, Count
J == 1..Count
VARIABLES s, k, need, last, ran, passed, proof
vars == <<s,k,need,last,ran,passed,proof>>
Live == {"held","running","stopping","unknown"}
Used == Cardinality({p \in J \X (1..Capacity) : p[2] <= k[p[1]]})
Init == /\ s = [j \in J |-> "new"] /\ k = [j \in J |-> 0]
        /\ need \in [J -> 1..Capacity] /\ last = 0 /\ ran = {} /\ passed = FALSE /\ proof = {}
Enqueue == /\ last < Count /\ last' = last + 1
           /\ s' = [s EXCEPT ![last+1] = "queued"]
           /\ UNCHANGED <<k,need,ran,passed,proof>>
Oldest(i) == \A j \in 1..(i-1) : s[j] # "queued"
Reserve(i) == /\ s[i] = "queued" /\ Oldest(i)
              /\ \E n \in need[i]..(Capacity-Used) : k' = [k EXCEPT ![i] = n]
              /\ s' = [s EXCEPT ![i] = "held"]
              /\ passed' = (passed \/ ~Oldest(i))
              /\ UNCHANGED <<need,last,ran,proof>>
Step(i,a,b) == /\ s[i] \in a /\ s' = [s EXCEPT ![i] = b]
               /\ k' = [k EXCEPT ![i] = IF b \in {"done","cancelled"} THEN 0 ELSE @]
               /\ ran' = IF b = "running" THEN ran \cup {i} ELSE ran
               /\ UNCHANGED <<need,last,passed,proof>>
Start(i) == i \notin proof /\ Step(i,{"held"},"running")
Cancel(i) == Step(i,{"queued","held"},"cancelled")
Stop(i) == Step(i,{"running"},"stopping")
Lost(i) == Step(i,{"running","stopping","held"},"unknown")
Confirm(i) == /\ s[i] \in Live /\ i \notin proof
              /\ proof' = proof \cup {i}
              /\ UNCHANGED <<s,k,need,last,ran,passed>>
Release(i) == i \in proof /\ Step(i,Live,"done")
Next == Enqueue \/ \E i \in J : Reserve(i) \/ Start(i) \/ Cancel(i) \/ Stop(i) \/ Lost(i) \/ Confirm(i) \/ Release(i)
Spec == Init /\ [][Next]_vars /\ WF_vars(Enqueue) /\ \A i \in J : WF_vars(Reserve(i)) /\ WF_vars(Confirm(i)) /\ WF_vars(Release(i))
Safe == /\ Used <= Capacity /\ ~passed
        /\ \A i \in J : /\ IF s[i] \in Live THEN k[i] \in need[i]..Capacity ELSE k[i] = 0
                        /\ s[i] = "cancelled" => i \notin ran
                        /\ s[i] = "done" => i \in proof
Progress == <>(\A i \in J : s[i] \in {"done","cancelled"})
=============================================================================
