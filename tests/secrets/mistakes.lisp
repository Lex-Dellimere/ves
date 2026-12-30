;;;; Mistakes for the compiler. Each has a name, the test that has to find it with a part of the
;;;; line that says so, and its changes: a file, the old text and the new one.

("no clearing"
 "residue" "leaves"
 ("ves/machine/secrecy/secret_calls.ves"
  "        stays_apart(work, work.shape.function, wrap(operation.constant, u32))
"
  "        stays_apart(work, work.shape.function, 0)
"))

("32 bytes too few"
 "residue" "leaves"
 ("ves/machine/secrecy/secret_depths.ves"
  "        max([((needed +% unit) -% 1) & 0xFFFF_FFFF_FFFF_FFE0, least])
"
  "        max([((needed +% unit) -% 1) & 0xFFFF_FFFF_FFFF_FFE0, least +% unit]) -% unit
"))

("moved secrets left in memory"
 "residue" "static memory"
 ("ves/check/evaluation/erasing.ves"
  "        when place.form == PlaceTerm and not is_in_frame(work, place) {
"
  "        when place.form == PlaceTerm and is_in_frame(work, place) {
"))

("a carved stack left out"
 "residue" "carved "
 ("ves/machine/halves/carved_calls.ves"
  "            when is_carved(held) and SecretCalls::holds(work, held.third) {
"
  "            when is_carved(held) and SecretCalls::holds(work, 0) {
"))

("a carved stack left after a fault"
 "residue" "carved_fault"
 ("ves/machine/halves/carved_calls.ves"
  "                true -> Bounded::append(work.secrets.carved, wrap(number, u32))
"
  "                true -> none
"))

("one register left out"
 "residue" "register r3"
 ("ves/thumb/selection/clearing.ves"
  "        each(2..3, (register) -> Numbers::load(work, register, 0))
"
  "        Numbers::load(work, 2, 0)
"))

("interrupts left out"
 "sweep" "interrupt before"
 ("ves/machine/secrecy/secret_depths.ves"
  "        returning(work, function) +| work.figures.nested_stack
"
  "        returning(work, function)
"))

("registers after memory"
 "sweep" "interrupt before"
 ("ves/thumb/selection/clearing.ves"
  "        each(2..3, (register) -> Numbers::load(work, register, 0))
"
  "")
 ("ves/thumb/selection/clearing.ves"
  "        Encoder::half(work, 0x4770)
    } $ {
"
  "        each(2..3, (register) -> Numbers::load(work, register, 0))
        Encoder::half(work, 0x4770)
    } $ {
"))

("faults on a board left out"
 "sweep" "fault before"
 ("ves/thumb/calls/returns.ves"
  "        Clearing::before_fault_restart(work)
"
  ""))

("the stack of the fault handler left out"
 "sweep" "fault handler"
 ("ves/thumb/selection/clearing.ves"
  "        clear_up_to(work, 2, 1, 2)
        clear_fault_stack(work, 1, 2)
"
  "        clear_up_to(work, 2, 1, 2)
"))

("a stack left as it was at startup"
 "sweep" "reset before"
 ("ves/thumb/calls/startup.ves"
  "        Clearing::at_startup(work)
"
  ""))

("registers left as they were at startup"
 "sweep" "reset before"
 ("ves/thumb/selection/clearing.ves"
  "        go_back_below(work, start, Encoder::stack)
        clear_kept(work)
"
  "        go_back_below(work, start, Encoder::stack)
"))

("a jump to the next program that clears nothing"
 "jump" "leaves"
 ("ves/thumb/calls/returns.ves"
  "        Clearing::before_exit(work)
        Numbers::load(work, 1, vector_table)
"
  "        Numbers::load(work, 1, vector_table)
"))

("values of a secret in the link register"
 "record" "leaves the key"
 ("ves/thumb/encoding/registers.ves"
  "        when is_taken or SecretCalls::holds(work, work.shape.function) {
"
  "        when is_taken {
")
 ("ves/thumb/selection/moves.ves"
  "        when SecretCalls::holds(work, work.shape.function) and swap_two(work) {
"
  "        when SecretCalls::holds(work, 0) and swap_two(work) {
"))

("a raw read that asks for no secret"
 "raw" "gives"
 ("ves/image/secret_table.ves"
  "        is_carved or has_secret_type(work, held.shown_type)
"
  "        is_carved
"))

("a secret field of a layout without its mark"
 "refused" "layout_division.ves is not refused"
 ("ves/check/layouts/fields.ves"
  "        kept = Places::kept_secret(work, term.kind, cut)
"
  "        kept = cut
"))

("a moved value left in its frame"
 "remains" "moved_on leaves"
 ("ves/check/evaluation/expressions.ves"
  "                    true -> Erasing::erase_moved(work, term)
"
  "                    true -> Erasing::erase(work, term)
"))

("messages left in their slots"
 "remains" "ported leaves"
 ("ves/check/evaluation/erasing.ves"
  "        when place.form == PlaceTerm and not is_in_frame(work, place) {
"
  "        when place.form == PlaceTerm and is_in_frame(work, place) {
"))

("a change parameter without its mark"
 "ways_out" "is let out"
 ("ves/check/calling/calls.ves"
  "        when Mismatches::refuse_change(work, term.kind, kind, term.node) {
"
  "        when Mismatches::refuse_change(work, kind, kind, term.node) {
"))

("members left out of a comparison"
 "ways_out" "is let out"
 ("ves/check/typing/equality.ves"
  "        inside = InnerMarks::within(work, kind)
"
  "        inside = Fitting::flow_marks(work, kind)
")
 ("ves/check/typing/equality.ves"
  "    use Check::States::InnerMarks
"
  ""))

("a finished buffer left as it is"
 "buffers" "finished leaves"
 ("ves/check/ownership/lost_buffers.ves"
  "            erase_at(work, work.guards.regained[index -% 1])
"
  "            _ = work.guards.regained[index -% 1]
"))

("a revoked buffer left as it is"
 "buffers" "pieces of the key"
 ("ves/check/states/guards.ves"
  "        LostBuffers::erase(work)
"
  "        none
"))
