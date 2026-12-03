module DBCacheRemoteListener : sig
  val process_xmlrpc : XMLRPC.xmlrpc -> XMLRPC.xmlrpc
  (** The reply that [handler] sends to a request. It raises an exception that
      it does not pass back, which the HTTP server answers with an error status.
      Exposed for Test_db_lowlevel *)
end

val handler : Http.Request.t -> Unix.file_descr -> 'a -> unit
(** HTTP handler for v1 of the remote DB access protocol *)
