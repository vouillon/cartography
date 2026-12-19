open Js_of_ocaml

let inflate_js =
  lazy
    (Js.Unsafe.js_expr
       {|(function (u8, length) {
           if (length < 0) return Promise.reject(new RangeError('deflate: negative length ' + length));
           var ds;
           try { ds = new DecompressionStream('deflate-raw'); } catch (e) { return Promise.reject(e); }
           var w = ds.writable.getWriter();
           w.write(u8).catch(function () {});
           w.close().catch(function () {});
           var r = ds.readable.getReader();
           var out = new Uint8Array(length), n = 0;
           function pump() {
             return r.read().then(function (res) {
               if (res.done) {
                 if (n !== length) throw new Error('deflate: ' + n + ' bytes, expected ' + length);
                 return out;
               }
               var c = res.value;
               if (c.length > length - n) {
                 r.cancel().catch(function () {});
                 throw new Error('deflate: more than ' + length + ' bytes');
               }
               out.set(c, n);
               n += c.length;
               return pump();
             });
           }
           return pump();
         })|})

let raw (u8 : Typed_array.uint8Array Js.t) ~length : string Promise.t =
  Promise.of_any
    (Js.Unsafe.fun_call (Lazy.force inflate_js)
       [| Js.Unsafe.inject u8; Js.Unsafe.inject length |])
  |> Promise.map (fun (a : Typed_array.uint8Array Js.t) ->
      Typed_array.String.of_uint8Array a)

let supported () =
  Js.Optdef.test
    (Js.Unsafe.get Js.Unsafe.global (Js.string "DecompressionStream"))
