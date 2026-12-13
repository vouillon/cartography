/* Glue between spatial_geom OCaml externals and kernels-rs geometry kernels. */

#include <stdint.h>
#include <caml/mlvalues.h>
#include <caml/bigarray.h>

extern intptr_t osmk_triangulate_polygon(
    const int32_t *xs, const int32_t *ys, uintptr_t n_verts,
    const intptr_t *rings_tagged, uintptr_t n_rings_plus_1,
    intptr_t offset, intptr_t *out_tagged, uintptr_t out_cap);

extern intptr_t osmk_triangulate_drain(intptr_t *out_tagged, uintptr_t out_cap);

extern int32_t osmk_ring_self_intersects_tagged(
    const intptr_t *xs_tagged, const intptr_t *ys_tagged, uintptr_t n, int64_t budget);

extern int32_t osmk_ring_self_intersects_i32(
    const int32_t *xs, const int32_t *ys, uintptr_t n0, int64_t budget);

extern int32_t osmk_locate_scaled_i32(
    const int32_t *xs, const int32_t *ys, uintptr_t n, int64_t s, int64_t px, int64_t py);

extern uintptr_t osmk_simplify_line(
    const int32_t *xs, const int32_t *ys, uintptr_t n, double tol2, intptr_t *out_tagged);

extern uintptr_t osmk_simplify_ring(
    const int32_t *xs, const int32_t *ys, uintptr_t n, double tol2,
    int32_t keep_minimum, intptr_t *out_tagged);

extern uintptr_t osmk_clip_ring_x(
    const int32_t *xs, const int32_t *ys, uintptr_t n, int64_t xmin, int64_t xmax);

extern void osmk_clip_ring_x_drain(
    intptr_t *out_xs, intptr_t *out_ys, intptr_t *out_src, uintptr_t len);

extern intptr_t osmk_clip_ring_y_finish(
    const int32_t *cxs, const int32_t *cys, uintptr_t cn,
    const intptr_t *wxs_tagged, const intptr_t *wys_tagged, const intptr_t *wsrc_tagged,
    uintptr_t wn, int64_t xmin, int64_t ymin, int64_t xmax, int64_t ymax,
    intptr_t *out_xs, intptr_t *out_ys, uintptr_t out_cap);

extern intptr_t osmk_clip_ring_full(
    const int32_t *cxs, const int32_t *cys, uintptr_t cn,
    int64_t xmin, int64_t ymin, int64_t xmax, int64_t ymax,
    intptr_t *out_xs, intptr_t *out_ys, uintptr_t out_cap);

extern intptr_t osmk_clip_out_drain(
    intptr_t *out_xs, intptr_t *out_ys, uintptr_t out_cap);

extern void osmk_polylabel_search(
    const int32_t *xs, const int32_t *ys, uintptr_t n_verts,
    const intptr_t *rings_tagged, uintptr_t n_rings_plus_1,
    int64_t ox, int64_t oy, double w, double hgt, double gx, double gy,
    double precision, double *out_xy);

/* Helper to get a non-volatile pointer to OCaml int array elements inside
   a [@@noalloc] stub (where no GC or concurrent OCaml write to this array occurs). */
static inline const intptr_t *int_array_cptr(value arr, mlsize_t pos)
{
  return (const intptr_t *)(const volatile void *)&Field(arr, pos);
}

static inline intptr_t *int_array_mptr(value arr, mlsize_t pos)
{
  return (intptr_t *)(volatile void *)&Field(arr, pos);
}

/* ---- Geom.Coords.of_arrays fast copy ---- */

intnat caml_osmg_int_array_to_i32_ba(value arr, value ba)
{
  mlsize_t n = Wosize_val(arr);
  if (n == 0) return 1;
  int32_t *dst = (int32_t *)Caml_ba_data_val(ba);
  const intptr_t *src = int_array_cptr(arr, 0);
  for (mlsize_t i = 0; i < n; i++) {
    intnat v = src[i] >> 1;
    if (v < -2147483648LL || v > 2147483647LL) return 0;
    dst[i] = (int32_t)v;
  }
  return 1;
}

value caml_osmg_int_array_to_i32_ba_byte(value arr, value ba)
{
  return Val_long(caml_osmg_int_array_to_i32_ba(arr, ba));
}

/* ---- Triangulate ---- */

intnat caml_osmg_triangulate_polygon(
    value xs, value ys, value rings, intnat offset, value out_arr, intnat out_pos)
{
  intnat n_verts = Caml_ba_array_val(xs)->dim[0];
  mlsize_t n_rings_p1 = Wosize_val(rings);
  mlsize_t out_len = Wosize_val(out_arr);
  if (n_verts < 3 || n_rings_p1 < 2 || out_pos < 0 || (mlsize_t)out_pos > out_len)
    return 0;
  const int32_t *px = (const int32_t *)Caml_ba_data_val(xs);
  const int32_t *py = (const int32_t *)Caml_ba_data_val(ys);
  const intptr_t *pr = int_array_cptr(rings, 0);
  uintptr_t cap = (uintptr_t)(out_len - (mlsize_t)out_pos);
  intptr_t *po = cap > 0 ? int_array_mptr(out_arr, (mlsize_t)out_pos) : NULL;
  return (intnat)osmk_triangulate_polygon(
      px, py, (uintptr_t)n_verts, pr, (uintptr_t)n_rings_p1,
      (intptr_t)offset, po, cap);
}

value caml_osmg_triangulate_polygon_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_triangulate_polygon(
      argv[0], argv[1], argv[2], Long_val(argv[3]), argv[4], Long_val(argv[5])));
}

intnat caml_osmg_triangulate_polygon_sub(
    value xs, value ys, intnat base, intnat n_verts, value rings, intnat offset, value out_arr, intnat out_pos)
{
  intnat xs_dim = Caml_ba_array_val(xs)->dim[0];
  intnat ys_dim = Caml_ba_array_val(ys)->dim[0];
  mlsize_t n_rings_p1 = Wosize_val(rings);
  mlsize_t out_len = Wosize_val(out_arr);
  if (base < 0 || n_verts < 3 || base + n_verts > xs_dim || base + n_verts > ys_dim
      || n_rings_p1 < 2 || out_pos < 0 || (mlsize_t)out_pos > out_len)
    return 0;
  const int32_t *px = (const int32_t *)Caml_ba_data_val(xs) + base;
  const int32_t *py = (const int32_t *)Caml_ba_data_val(ys) + base;
  const intptr_t *pr = int_array_cptr(rings, 0);
  uintptr_t cap = (uintptr_t)(out_len - (mlsize_t)out_pos);
  intptr_t *po = cap > 0 ? int_array_mptr(out_arr, (mlsize_t)out_pos) : NULL;
  return (intnat)osmk_triangulate_polygon(
      px, py, (uintptr_t)n_verts, pr, (uintptr_t)n_rings_p1,
      (intptr_t)offset, po, cap);
}

value caml_osmg_triangulate_polygon_sub_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_triangulate_polygon_sub(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]),
      argv[4], Long_val(argv[5]), argv[6], Long_val(argv[7])));
}

intnat caml_osmg_triangulate_drain(value out_arr, intnat out_pos)
{
  mlsize_t out_len = Wosize_val(out_arr);
  if (out_pos < 0 || (mlsize_t)out_pos > out_len) return 0;
  uintptr_t cap = (uintptr_t)(out_len - (mlsize_t)out_pos);
  intptr_t *po = cap > 0 ? int_array_mptr(out_arr, (mlsize_t)out_pos) : NULL;
  return (intnat)osmk_triangulate_drain(po, cap);
}

value caml_osmg_triangulate_drain_byte(value out_arr, value out_pos)
{
  return Val_long(caml_osmg_triangulate_drain(out_arr, Long_val(out_pos)));
}

/* ---- Predicates.ring_self_intersects ---- */

intnat caml_osmg_ring_self_intersects_tagged(value xs, value ys, intnat n, intnat budget)
{
  if (n < 3) return 0;
  return (intnat)osmk_ring_self_intersects_tagged(
      int_array_cptr(xs, 0), int_array_cptr(ys, 0), (uintptr_t)n, (int64_t)budget);
}

value caml_osmg_ring_self_intersects_tagged_byte(value xs, value ys, value n, value budget)
{
  return Val_long(caml_osmg_ring_self_intersects_tagged(xs, ys, Long_val(n), Long_val(budget)));
}

intnat caml_osmg_ring_self_intersects_i32(value xs, value ys, intnat budget)
{
  intnat n0 = Caml_ba_array_val(xs)->dim[0];
  if (n0 < 3) return 0;
  return (intnat)osmk_ring_self_intersects_i32(
      (const int32_t *)Caml_ba_data_val(xs),
      (const int32_t *)Caml_ba_data_val(ys),
      (uintptr_t)n0, (int64_t)budget);
}

value caml_osmg_ring_self_intersects_i32_byte(value xs, value ys, value budget)
{
  return Val_long(caml_osmg_ring_self_intersects_i32(xs, ys, Long_val(budget)));
}

intnat caml_osmg_locate_scaled_i32(value xs, value ys, intnat s, intnat px, intnat py)
{
  intnat n = Caml_ba_array_val(xs)->dim[0];
  if (n <= 0) return 0;
  return (intnat)osmk_locate_scaled_i32(
      (const int32_t *)Caml_ba_data_val(xs),
      (const int32_t *)Caml_ba_data_val(ys),
      (uintptr_t)n, (int64_t)s, (int64_t)px, (int64_t)py);
}

value caml_osmg_locate_scaled_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_locate_scaled_i32(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]), Long_val(argv[4])));
}

/* ---- Simplify ---- */

intnat caml_osmg_simplify_line(value xs, value ys, double tol2, value out_arr)
{
  intnat n = Caml_ba_array_val(xs)->dim[0];
  if (n <= 0) return 0;
  return (intnat)osmk_simplify_line(
      (const int32_t *)Caml_ba_data_val(xs),
      (const int32_t *)Caml_ba_data_val(ys),
      (uintptr_t)n, tol2, int_array_mptr(out_arr, 0));
}

value caml_osmg_simplify_line_byte(value xs, value ys, value tol2, value out_arr)
{
  return Val_long(caml_osmg_simplify_line(xs, ys, Double_val(tol2), out_arr));
}

intnat caml_osmg_simplify_ring(value xs, value ys, double tol2, intnat keep_min, value out_arr)
{
  intnat n = Caml_ba_array_val(xs)->dim[0];
  if (n < 3) return 0;
  return (intnat)osmk_simplify_ring(
      (const int32_t *)Caml_ba_data_val(xs),
      (const int32_t *)Caml_ba_data_val(ys),
      (uintptr_t)n, tol2, (int32_t)keep_min, int_array_mptr(out_arr, 0));
}

value caml_osmg_simplify_ring_byte(value xs, value ys, value tol2, value keep_min, value out_arr)
{
  return Val_long(caml_osmg_simplify_ring(xs, ys, Double_val(tol2), Long_val(keep_min), out_arr));
}

/* ---- Clip ---- */

intnat caml_osmg_clip_ring_x(value xs, value ys, intnat xmin, intnat xmax)
{
  intnat n = Caml_ba_array_val(xs)->dim[0];
  if (n < 3) return 0;
  return (intnat)osmk_clip_ring_x(
      (const int32_t *)Caml_ba_data_val(xs),
      (const int32_t *)Caml_ba_data_val(ys),
      (uintptr_t)n, (int64_t)xmin, (int64_t)xmax);
}

value caml_osmg_clip_ring_x_byte(value xs, value ys, value xmin, value xmax)
{
  return Val_long(caml_osmg_clip_ring_x(xs, ys, Long_val(xmin), Long_val(xmax)));
}

value caml_osmg_clip_ring_x_drain(value out_xs, value out_ys, value out_src, intnat len)
{
  if (len > 0) {
    osmk_clip_ring_x_drain(
        int_array_mptr(out_xs, 0), int_array_mptr(out_ys, 0),
        int_array_mptr(out_src, 0), (uintptr_t)len);
  }
  return Val_unit;
}

value caml_osmg_clip_ring_x_drain_byte(value out_xs, value out_ys, value out_src, value len)
{
  return caml_osmg_clip_ring_x_drain(out_xs, out_ys, out_src, Long_val(len));
}

intnat caml_osmg_clip_ring_y_finish(
    value cxs, value cys, value wxs, value wys, value wsrc,
    value rect, value out_xs, value out_ys, intnat out_pos)
{
  intnat cn = Caml_ba_array_val(cxs)->dim[0];
  mlsize_t wn = Wosize_val(wxs);
  mlsize_t ox_len = Wosize_val(out_xs);
  mlsize_t oy_len = Wosize_val(out_ys);
  mlsize_t out_len = ox_len < oy_len ? ox_len : oy_len;
  if (cn < 3 || wn == 0 || out_pos < 0 || (mlsize_t)out_pos > out_len) return 0;
  int64_t xmin = (int64_t)Long_val(Field(rect, 0));
  int64_t ymin = (int64_t)Long_val(Field(rect, 1));
  int64_t xmax = (int64_t)Long_val(Field(rect, 2));
  int64_t ymax = (int64_t)Long_val(Field(rect, 3));
  uintptr_t cap = (uintptr_t)(out_len - (mlsize_t)out_pos);
  intptr_t *px = cap > 0 ? int_array_mptr(out_xs, (mlsize_t)out_pos) : NULL;
  intptr_t *py = cap > 0 ? int_array_mptr(out_ys, (mlsize_t)out_pos) : NULL;
  return (intnat)osmk_clip_ring_y_finish(
      (const int32_t *)Caml_ba_data_val(cxs),
      (const int32_t *)Caml_ba_data_val(cys),
      (uintptr_t)cn,
      int_array_cptr(wxs, 0), int_array_cptr(wys, 0), int_array_cptr(wsrc, 0),
      (uintptr_t)wn, xmin, ymin, xmax, ymax, px, py, cap);
}

value caml_osmg_clip_ring_y_finish_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_clip_ring_y_finish(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5],
      argv[6], argv[7], Long_val(argv[8])));
}

intnat caml_osmg_clip_ring_full(
    value cxs, value cys, value rect, value out_xs, value out_ys, intnat out_pos)
{
  intnat cn = Caml_ba_array_val(cxs)->dim[0];
  mlsize_t ox_len = Wosize_val(out_xs);
  mlsize_t oy_len = Wosize_val(out_ys);
  mlsize_t out_len = ox_len < oy_len ? ox_len : oy_len;
  if (cn < 3 || out_pos < 0 || (mlsize_t)out_pos > out_len) return 0;
  int64_t xmin = (int64_t)Long_val(Field(rect, 0));
  int64_t ymin = (int64_t)Long_val(Field(rect, 1));
  int64_t xmax = (int64_t)Long_val(Field(rect, 2));
  int64_t ymax = (int64_t)Long_val(Field(rect, 3));
  uintptr_t cap = (uintptr_t)(out_len - (mlsize_t)out_pos);
  intptr_t *px = cap > 0 ? int_array_mptr(out_xs, (mlsize_t)out_pos) : NULL;
  intptr_t *py = cap > 0 ? int_array_mptr(out_ys, (mlsize_t)out_pos) : NULL;
  return (intnat)osmk_clip_ring_full(
      (const int32_t *)Caml_ba_data_val(cxs),
      (const int32_t *)Caml_ba_data_val(cys),
      (uintptr_t)cn, xmin, ymin, xmax, ymax, px, py, cap);
}

value caml_osmg_clip_ring_full_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_clip_ring_full(
      argv[0], argv[1], argv[2], argv[3], argv[4], Long_val(argv[5])));
}

intnat caml_osmg_clip_out_drain(value out_xs, value out_ys, intnat out_pos)
{
  mlsize_t ox_len = Wosize_val(out_xs);
  mlsize_t oy_len = Wosize_val(out_ys);
  mlsize_t out_len = ox_len < oy_len ? ox_len : oy_len;
  if (out_pos < 0 || (mlsize_t)out_pos > out_len) return 0;
  uintptr_t cap = (uintptr_t)(out_len - (mlsize_t)out_pos);
  intptr_t *px = cap > 0 ? int_array_mptr(out_xs, (mlsize_t)out_pos) : NULL;
  intptr_t *py = cap > 0 ? int_array_mptr(out_ys, (mlsize_t)out_pos) : NULL;
  return (intnat)osmk_clip_out_drain(px, py, cap);
}

value caml_osmg_clip_out_drain_byte(value out_xs, value out_ys, value out_pos)
{
  return Val_long(caml_osmg_clip_out_drain(out_xs, out_ys, Long_val(out_pos)));
}

/* ---- Polylabel ---- */

value caml_osmg_polylabel_search(
    value xs, value ys, value rings, intnat ox, intnat oy,
    double w, double hgt, double gx, double gy, double precision, value out_xy)
{
  intnat n_verts = Caml_ba_array_val(xs)->dim[0];
  mlsize_t n_rings_p1 = Wosize_val(rings);
  double res[2] = { gx, gy };
  if (n_verts > 0 && n_rings_p1 >= 2) {
    osmk_polylabel_search(
        (const int32_t *)Caml_ba_data_val(xs),
        (const int32_t *)Caml_ba_data_val(ys),
        (uintptr_t)n_verts,
        int_array_cptr(rings, 0),
        (uintptr_t)n_rings_p1,
        (int64_t)ox, (int64_t)oy, w, hgt, gx, gy, precision, res);
  }
  Store_double_field(out_xy, 0, res[0]);
  Store_double_field(out_xy, 1, res[1]);
  return Val_unit;
}

value caml_osmg_polylabel_search_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_polylabel_search(
      argv[0], argv[1], argv[2], Long_val(argv[3]), Long_val(argv[4]),
      Double_val(argv[5]), Double_val(argv[6]), Double_val(argv[7]),
      Double_val(argv[8]), Double_val(argv[9]), argv[10]);
}
