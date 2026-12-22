open Js_of_ocaml

let url ~map_url kind = Filename.remove_extension map_url ^ "." ^ kind ^ ".json"

let probe url f =
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          {|(function (url, f) {
              fetch(url, { method: 'HEAD' }).then(function (r) { return r.ok; },
                                                  function () { return true; })
                .then(function (ok) { if (ok) f(); });
            })|})
       [|
         Js.Unsafe.inject (Js.string url); Js.Unsafe.inject (Js.wrap_callback f);
       |])
