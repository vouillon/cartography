(** The signs of marked hiking and cycle routes: the waymark painted along a
    path ([osmc:symbol]), or the route's number. They are labels ({!Map_labels})
    whose text says what to draw, in classes of their own ({!kind}): up to
    {!max_signs} signs side by side.

    The text of a label: its signs, separated by ['|'], each of fields separated
    by [':']:

    - the ground: a colour ([white]), or [#i], [#n], [#r], [#l] for the number
      of an international, national, regional or local cycle route, [#h] for
      that of a hiking route;
    - then shapes, [COLOUR_SHAPE] ([red_lower]);
    - then, if there is a text, [=TEXT] and [~COLOUR] (left out: white on the
      number of a cycle route, else black).

    So [white:white_upper:red_lower|white:yellow_bar] is the sign of a French GR
    path beside that of a local walk.

    Then the routes, not drawn: for each sign, a tab and its routes, separated
    by ['|'], each the {!rank} of its network and its name
    ([...<TAB>1GR 5 · Sentier du Nord<TAB>3Tour du lac]). *)

type shape =
  | Bar  (** Across the middle. *)
  | Stripe  (** Down the middle. *)
  | Upper
  | Lower
  | Left
  | Right
  | Frame
  | Circle  (** A ring. *)
  | Dot
  | Cross
  | X
  | Slash
  | Backslash
  | Diamond
  | Diamond_line
  | Triangle
  | Triangle_turned
  | Triangle_line
  | Rectangle
  | Rectangle_line
  | Corner
  | Hexagon
  | Pointer  (** A triangle pointing right. *)
  | Left_pointer
  | Arrow
  | Left_arrow
  | Fork
  | Shell

type network = International | National | Regional | Local
type ground = Colour of string | Cycle_number of network | Hiking_number

type t = {
  ground : ground;
  shapes : (string * shape) list;  (** Colour names, each with its shape. *)
  text : string;  (** At most {!max_text} code points; may be empty. *)
  ink : string;  (** The colour of the text. *)
}

val max_signs : int
val max_text : int

val network : string option -> network
(** Of a route's [network] ([icn], [nwn], ...); [Local] by default. *)

val rank : network -> int
(** From 0, international, to 3. *)

val of_rank : int -> network

val of_osmc : string -> t option
(** Of an [osmc:symbol] ([waycolour:ground:shape:shape:text:colour], the last
    ones optional; the colour of the way is not used). [None] when it has
    nothing to show, or a shape or colour not known: better no sign than a wrong
    one. *)

val number : ground -> string -> t option
(** A sign with a [ref] (its first value). [None] when empty or too long. *)

val to_string : t -> string
val of_string : string -> t option

val signs : string -> t list
(** Of the text of a label; signs not understood are left out. *)

(** {1 The routes of the signs} *)

type route = { network : network; name : string  (** [""] when it has none. *) }

val route_name :
  ?name:string -> ?ref:string -> ?from:string -> ?to_:string -> unit -> string
(** What to call a route, from its tags: its name, after its [ref] unless the
    name says it; else its [ref], or its ends; else [""]. *)

val label : (string * route) list -> string
(** The text of a label, from signs ({!to_string}) and a route of each, the most
    important first: at most {!max_signs} signs, each once with its routes (a
    few). *)

val split : string -> string * string
(** The text of a label: what is drawn, and the rest, for {!routes}. *)

val routes : string -> route list list
(** Of the second part of {!split}: those of each sign. *)

val colour : string -> Map_pack.colour
(** Of a name (black if not known). *)

val ground_colours : t -> Map_pack.colour * Map_pack.colour
(** Of the ground and of the edge. *)

(** {1 Label classes} *)

val line_class : cycle:bool -> network -> string
(** The class of the lines of the routes below full detail: one for the
    international and national ones (the only class, of all the routes, in maps
    before December 22, 2026), one for the regional ones and one for the local
    ones. A way has the one of its widest network. In full detail, all are drawn
    as the first. *)

val line_classes : cycle:bool -> string list
(** All of them. *)

val is_line : cycle:bool -> string -> bool
(** Whether this class is one of those. *)

val hiking : string
val hiking_major : string
val cycling : string

val cycling_major : string
(** The names of the label classes: all the routes of a way, and further out
    those that are not local only. *)

val kind : string -> [ `Hiking | `Cycling ] option
(** Of the name of a label class; [None] for the others. *)

(** {1 Sizes} *)

val side : Map_labels.style -> float
(** The height of a sign, and the least width, CSS pixels. *)

val gap : Map_labels.style -> float
(** Between two signs. *)

val width : Map_labels.style -> (string -> float) -> t -> float
(** Of one sign, given how wide a text is (both in the same unit as {!side}). *)

val total_width : Map_labels.style -> (string -> float) -> string -> float
(** Of the text of a label. *)

val index_at : Map_labels.style -> (string -> float) -> string -> float -> int
(** The sign at a place, given from the middle of the signs: the nearest. *)

val least_width : Map_labels.style -> string -> float
(** A lower bound of {!total_width}, without measuring. *)

val guess_width : Map_labels.style -> string -> float
(** About {!total_width}, without measuring (rather too wide). *)
