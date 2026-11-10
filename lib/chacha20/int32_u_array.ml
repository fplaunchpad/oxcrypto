external get : int32_u array @ local -> int -> int32_u = "%array_safe_get"

external set : int32_u array @ local -> int -> int32_u -> unit
  = "%array_safe_set"

external ( .%() ) : int32_u array @ local -> int -> int32_u = "%array_safe_get"

external ( .%()<- ) : int32_u array @ local -> int -> int32_u -> unit
  = "%array_safe_set"

external uget : int32_u array @ local -> int -> int32_u = "%array_unsafe_get"

external uset : int32_u array @ local -> int -> int32_u -> unit
  = "%array_unsafe_set"

external len : int32_u array @ local -> int = "%array_length"
external make : int -> int32_u -> int32_u array = "%makearray_dynamic"
