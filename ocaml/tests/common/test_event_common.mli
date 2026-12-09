(** Provides helpers required for testing functions that use the
    event mechanism. *)

val start_periodic_scheduler : unit -> unit
(** Starts the scheduler thread and registers the event hooks, only once.
    Event.from needs this thread to return after its timeout. *)

val event_setup_common : unit -> Context.t * [`session] Ref.t
(** Creates a new test environment suitable for testing functions
    interacting with xapi's event mechanism.
    Calls {!Test_common.make_test_database} to setup an initial
    test database. *)
