open Map_format

let css (s : Map_labels.style) ~dpr =
  Printf.sprintf
    {|%s%s%.2fpx "Noto Sans", "DejaVu Sans", Roboto, "Helvetica Neue", Arial, sans-serif|}
    (if s.italic then "italic " else "")
    (if s.bold then "bold " else "")
    (s.size_px *. dpr)
