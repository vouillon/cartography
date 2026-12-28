let step = 18.1
let high = 980.
let high_detail = 1 + int_of_float (high /. step)

let is_high (styles : Map_labels.style array) ~cls ~priority ~text =
  priority mod 1000 >= 500 + high_detail
  && cls >= 0
  && cls < Array.length styles
  && (match styles.(cls).name with
    | "poi_peak" | "poi_volcano" -> true
    | _ -> false)
  && not (String.equal text "")

(* [Label_style]: the suburbs start at 450,000, a park of 10,000 square kilometres is at
   406,000. More than [Label_place]'s 10,000 for a label kept from the step below both
   ways: a park shown first gives its room, a suburb does not. *)
let priority p = 417_000 + (p mod 500)
