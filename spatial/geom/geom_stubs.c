/* Glue between spatial_geom OCaml externals and kernels-rs geometry kernels. */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/bigarray.h>
#include <caml/memory.h>
#include <caml/threads.h>

extern intptr_t osmk_triangulate_polygon(
    const int32_t *xs, const int32_t *ys, uintptr_t n_verts,
    const intptr_t *rings_tagged, uintptr_t n_rings_plus_1,
    intptr_t offset, intptr_t *out_tagged, uintptr_t out_cap);

extern intptr_t osmk_triangulate_drain(intptr_t *out_tagged, uintptr_t out_cap);

extern intptr_t osmk_row_error_tagged(
    const intptr_t *xs_tagged, const intptr_t *ys_tagged, uintptr_t n_verts,
    const intptr_t *parts_tagged, uintptr_t n_parts_plus_1,
    const intptr_t *polys_tagged, uintptr_t n_polys_plus_1);

extern int32_t osmk_ring_self_intersects_tagged(
    const intptr_t *xs_tagged, const intptr_t *ys_tagged, uintptr_t n, int64_t budget);

extern int32_t osmk_ring_self_intersects_i32(
    const int32_t *xs, const int32_t *ys, uintptr_t n0, int64_t budget);

extern int32_t osmk_locate_scaled_i32(
    const int32_t *xs, const int32_t *ys, uintptr_t n, int64_t s, int64_t px, int64_t py);

extern uintptr_t osmk_simplify_line(
    const int32_t *xs, const int32_t *ys, uintptr_t n, double tol2, intptr_t *out_tagged);

extern intptr_t osmk_simplify_line_tagged(
    const intptr_t *xs_tagged, const intptr_t *ys_tagged, uintptr_t n,
    double tol2, intptr_t *out_tagged);

extern uintptr_t osmk_simplify_ring(
    const int32_t *xs, const int32_t *ys, uintptr_t n, double tol2,
    int32_t keep_minimum, intptr_t *out_tagged);

extern intptr_t osmk_simplify_ring_tagged(
    const intptr_t *xs_tagged, const intptr_t *ys_tagged, uintptr_t n,
    double tol2, int32_t keep_minimum, intptr_t *out_tagged);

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

extern void osmk_polylabel_tagged(
    const intptr_t *xs_tagged, const intptr_t *ys_tagged, uintptr_t n_verts,
    const intptr_t *rings_tagged, uintptr_t n_rings_plus_1,
    uintptr_t r0_idx, uintptr_t r1_idx, double precision_in,
    int64_t *out_xy, double *out_dist);

extern intptr_t osmk_tier_snap_single_i32(
    const int32_t *lons, const int32_t *lats, uintptr_t nv_in,
    double origin_x, double origin_y, double quantum,
    uint32_t flags, int64_t cx, int64_t cy, int64_t gcell,
    intptr_t *out_x_tagged, intptr_t *out_y_tagged);

extern intptr_t osmk_tier_snap_single_i32_to_i32(
    const int32_t *lons, const int32_t *lats, uintptr_t nv_in,
    double origin_x, double origin_y, double quantum,
    uint32_t flags, int64_t cx, int64_t cy, int64_t gcell,
    int32_t *out_x_i32, int32_t *out_y_i32);

extern void osmk_project_y_tagged(
    const intptr_t *ys_tagged, intptr_t *py_tagged, uintptr_t n);

extern void osmk_unproj_y_tagged(
    const intptr_t *py_tagged, intptr_t *out_tagged, uintptr_t n);

extern void osmk_emit_ring_unproj_tagged(
    const intptr_t *xs_tagged, const intptr_t *py_tagged,
    const intptr_t *idx_tagged,
    intptr_t *rx_tagged, intptr_t *ry_tagged, uintptr_t n);

extern void osmk_project_grid_tagged(
    const intptr_t *xs_tagged, const intptr_t *ys_tagged,
    intptr_t *gx_tagged, intptr_t *gy_tagged, uintptr_t n,
    double origin_x, double origin_y, double quantum);

extern void osmk_rings_meet_reset(uintptr_t total_edges);
extern void osmk_rings_meet_push_tagged(
    uint32_t ring, const intptr_t *xs_tagged, const intptr_t *ys_tagged, uintptr_t m);
extern int32_t osmk_rings_meet_run(void);

extern int32_t osmk_tri_fast_walk_i32(
    const int32_t *tris, uintptr_t nt, intptr_t *masks_tagged);
extern int32_t osmk_tri_encode_general_i32(
    const int32_t *tris, uintptr_t n,
    intptr_t *masks_tagged, intptr_t *walk_offs_tagged, intptr_t *walk_verts_tagged);
extern int32_t osmk_tri_encode_general_tagged(
    const intptr_t *tris_tagged, uintptr_t n,
    intptr_t *masks_tagged, intptr_t *walk_offs_tagged, intptr_t *walk_verts_tagged);
extern void osmk_slice_boxes_i32(
    const int32_t *ixs, const int32_t *iys, const int32_t *voffs, uintptr_t len,
    double *bx0, double *by0, double *bx1, double *by1);
extern void osmk_check_fill_i32(
    const int32_t *xs, const int32_t *ys, uintptr_t v0,
    const int32_t *parts, uintptr_t p0,
    const uint8_t *polys_ptr, int32_t polys_is_i32, uintptr_t poly_lo, uintptr_t poly_hi,
    const int32_t *tris, uintptr_t t0, uintptr_t t1,
    intptr_t *out_tagged);

extern intptr_t osmk_triangulate_single_ring_i32(
    const int32_t *xs, const int32_t *ys, uintptr_t len,
    int32_t *out_i32, uintptr_t out_cap);
extern intptr_t osmk_triangulate_drain_i32(int32_t *out_i32, uintptr_t out_cap);
extern void osmk_v3_pack_group_points_i32(
    const intptr_t *order_tagged, uintptr_t g0, uintptr_t g1, uintptr_t f0_grp,
    int64_t oxq, int64_t oyq, int32_t layout_code, int32_t raw_ring_parts,
    const int32_t *cm, uintptr_t cs,
    const int32_t *c_ixs, const int32_t *c_iys, const int32_t *c_parts,
    intptr_t *anchors_tagged, intptr_t *deltas_tagged, intptr_t *part_lens_tagged,
    uintptr_t p_start, uintptr_t dl_start, uintptr_t pl_start,
    intptr_t *out_state_tagged);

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

intnat caml_osmg_row_error_tagged(value xs, value ys, value parts, value polys)
{
  mlsize_t n_verts = Wosize_val(xs);
  mlsize_t n_parts = Wosize_val(parts);
  mlsize_t n_polys = Wosize_val(polys);
  if (Wosize_val(ys) != n_verts || n_parts < 2 || n_polys < 2) return 0;
  return (intnat)osmk_row_error_tagged(
      int_array_cptr(xs, 0), int_array_cptr(ys, 0), (uintptr_t)n_verts,
      int_array_cptr(parts, 0), (uintptr_t)n_parts,
      int_array_cptr(polys, 0), (uintptr_t)n_polys);
}

value caml_osmg_row_error_tagged_byte(value xs, value ys, value parts, value polys)
{
  return Val_long(caml_osmg_row_error_tagged(xs, ys, parts, polys));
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

intnat caml_osmg_simplify_line_tagged(
    value xs, value ys, intnat off, intnat n, double tol2, value out_arr)
{
  if (n <= 0) return 0;
  if (off < 0 || (mlsize_t)(off + n) > Wosize_val(xs)
      || (mlsize_t)(off + n) > Wosize_val(ys)
      || (mlsize_t)n > Wosize_val(out_arr))
    return -1;
  return (intnat)osmk_simplify_line_tagged(
      int_array_cptr(xs, (mlsize_t)off),
      int_array_cptr(ys, (mlsize_t)off),
      (uintptr_t)n, tol2, int_array_mptr(out_arr, 0));
}

value caml_osmg_simplify_line_tagged_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_simplify_line_tagged(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]),
      Double_val(argv[4]), argv[5]));
}

intnat caml_osmg_simplify_ring_tagged(
    value xs, value ys, intnat off, intnat n, double tol2, intnat keep_min, value out_arr)
{
  if (n <= 0) return 0;
  if (off < 0 || (mlsize_t)(off + n) > Wosize_val(xs)
      || (mlsize_t)(off + n) > Wosize_val(ys)
      || (mlsize_t)n > Wosize_val(out_arr))
    return -1;
  return (intnat)osmk_simplify_ring_tagged(
      int_array_cptr(xs, (mlsize_t)off),
      int_array_cptr(ys, (mlsize_t)off),
      (uintptr_t)n, tol2, (int32_t)keep_min, int_array_mptr(out_arr, 0));
}

value caml_osmg_simplify_ring_tagged_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_simplify_ring_tagged(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]),
      Double_val(argv[4]), Long_val(argv[5]), argv[6]));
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

value caml_osmg_polylabel_tagged(
    value xs, value ys, value rings, intnat r0, intnat r1,
    double precision, value out_xy, value out_dist)
{
  mlsize_t n_xs = Wosize_val(xs);
  mlsize_t n_ys = Wosize_val(ys);
  mlsize_t n_verts = n_xs < n_ys ? n_xs : n_ys;
  mlsize_t n_rings_p1 = Wosize_val(rings);
  int64_t res_xy[2] = { 0, 0 };
  double res_d = 0.0;
  if (n_verts > 0 && r0 >= 0 && r1 > r0
      && (mlsize_t)r1 < n_rings_p1) {
    osmk_polylabel_tagged(
        int_array_cptr(xs, 0), int_array_cptr(ys, 0), (uintptr_t)n_verts,
        int_array_cptr(rings, 0), (uintptr_t)n_rings_p1,
        (uintptr_t)r0, (uintptr_t)r1, precision, res_xy, &res_d);
  }
  Field(out_xy, 0) = Val_long((intnat)res_xy[0]);
  Field(out_xy, 1) = Val_long((intnat)res_xy[1]);
  Store_double_field(out_dist, 0, res_d);
  return Val_unit;
}

value caml_osmg_polylabel_tagged_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_polylabel_tagged(
      argv[0], argv[1], argv[2], Long_val(argv[3]), Long_val(argv[4]),
      Double_val(argv[5]), argv[6], argv[7]);
}

/* ---- Mercator projection & fused Tier-3 single-part snap ---- */

intnat caml_osmg_tier_snap_single_i32(
    value lons_ba, intnat l0, value lats_ba, intnat t0, intnat nv_in,
    double origin_x, double origin_y, double quantum,
    intnat flags, intnat cx, intnat cy, intnat gcell,
    value out_x, value out_y)
{
  if (nv_in <= 0) return 0;
  intnat ldim = Caml_ba_array_val(lons_ba)->dim[0];
  intnat tdim = Caml_ba_array_val(lats_ba)->dim[0];
  if (l0 < 0 || t0 < 0 || l0 + nv_in > ldim || t0 + nv_in > tdim) return 0;
  if ((mlsize_t)nv_in > Wosize_val(out_x) || (mlsize_t)nv_in > Wosize_val(out_y)) return 0;
  const int32_t *pl = (const int32_t *)Caml_ba_data_val(lons_ba) + l0;
  const int32_t *pt = (const int32_t *)Caml_ba_data_val(lats_ba) + t0;
  return (intnat)osmk_tier_snap_single_i32(
      pl, pt, (uintptr_t)nv_in,
      origin_x, origin_y, quantum,
      (uint32_t)flags, (int64_t)cx, (int64_t)cy, (int64_t)gcell,
      int_array_mptr(out_x, 0), int_array_mptr(out_y, 0));
}

value caml_osmg_tier_snap_single_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_tier_snap_single_i32(
      argv[0], Long_val(argv[1]), argv[2], Long_val(argv[3]), Long_val(argv[4]),
      Double_val(argv[5]), Double_val(argv[6]), Double_val(argv[7]),
      Long_val(argv[8]), Long_val(argv[9]), Long_val(argv[10]), Long_val(argv[11]),
      argv[12], argv[13]));
}

intnat caml_osmg_tier_snap_single_i32_ba(
    value lons_ba, intnat l0, value lats_ba, intnat t0, intnat nv_in,
    double origin_x, double origin_y, double quantum,
    intnat flags, intnat cx, intnat cy, intnat gcell,
    value out_x_ba, value out_y_ba)
{
  if (nv_in <= 0) return 0;
  intnat ldim = Caml_ba_array_val(lons_ba)->dim[0];
  intnat tdim = Caml_ba_array_val(lats_ba)->dim[0];
  intnat oxdim = Caml_ba_array_val(out_x_ba)->dim[0];
  intnat oydim = Caml_ba_array_val(out_y_ba)->dim[0];
  if (l0 < 0 || t0 < 0 || l0 + nv_in > ldim || t0 + nv_in > tdim) return 0;
  if (nv_in > oxdim || nv_in > oydim) return 0;
  const int32_t *pl = (const int32_t *)Caml_ba_data_val(lons_ba) + l0;
  const int32_t *pt = (const int32_t *)Caml_ba_data_val(lats_ba) + t0;
  int32_t *ox = (int32_t *)Caml_ba_data_val(out_x_ba);
  int32_t *oy = (int32_t *)Caml_ba_data_val(out_y_ba);
  return (intnat)osmk_tier_snap_single_i32_to_i32(
      pl, pt, (uintptr_t)nv_in,
      origin_x, origin_y, quantum,
      (uint32_t)flags, (int64_t)cx, (int64_t)cy, (int64_t)gcell,
      ox, oy);
}

value caml_osmg_tier_snap_single_i32_ba_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_tier_snap_single_i32_ba(
      argv[0], Long_val(argv[1]), argv[2], Long_val(argv[3]), Long_val(argv[4]),
      Double_val(argv[5]), Double_val(argv[6]), Double_val(argv[7]),
      Long_val(argv[8]), Long_val(argv[9]), Long_val(argv[10]), Long_val(argv[11]),
      argv[12], argv[13]));
}

value caml_osmg_tier_snap_single_i32_ba_rel(
    value lons_ba, value v_l0, value lats_ba, value v_t0, value v_nv_in,
    value v_origin_x, value v_origin_y, value v_quantum,
    value v_flags, value v_cx, value v_cy, value v_gcell,
    value out_x_ba, value out_y_ba)
{
  CAMLparam4(lons_ba, lats_ba, out_x_ba, out_y_ba);
  intnat l0 = Long_val(v_l0);
  intnat t0 = Long_val(v_t0);
  intnat nv_in = Long_val(v_nv_in);
  if (nv_in <= 0) CAMLreturn(Val_long(0));
  intnat ldim = Caml_ba_array_val(lons_ba)->dim[0];
  intnat tdim = Caml_ba_array_val(lats_ba)->dim[0];
  intnat oxdim = Caml_ba_array_val(out_x_ba)->dim[0];
  intnat oydim = Caml_ba_array_val(out_y_ba)->dim[0];
  if (l0 < 0 || t0 < 0 || l0 + nv_in > ldim || t0 + nv_in > tdim) CAMLreturn(Val_long(0));
  if (nv_in > oxdim || nv_in > oydim) CAMLreturn(Val_long(0));
  double origin_x = Double_val(v_origin_x);
  double origin_y = Double_val(v_origin_y);
  double quantum = Double_val(v_quantum);
  uint32_t flags = (uint32_t)Long_val(v_flags);
  int64_t cx = (int64_t)Long_val(v_cx);
  int64_t cy = (int64_t)Long_val(v_cy);
  int64_t gcell = (int64_t)Long_val(v_gcell);
  const int32_t *pl = (const int32_t *)Caml_ba_data_val(lons_ba) + l0;
  const int32_t *pt = (const int32_t *)Caml_ba_data_val(lats_ba) + t0;
  int32_t *ox = (int32_t *)Caml_ba_data_val(out_x_ba);
  int32_t *oy = (int32_t *)Caml_ba_data_val(out_y_ba);
  caml_release_runtime_system();
  intptr_t r = osmk_tier_snap_single_i32_to_i32(
      pl, pt, (uintptr_t)nv_in, origin_x, origin_y, quantum, flags, cx, cy, gcell, ox, oy);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmg_tier_snap_single_i32_ba_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_tier_snap_single_i32_ba_rel(
      argv[0], argv[1], argv[2], argv[3], argv[4],
      argv[5], argv[6], argv[7],
      argv[8], argv[9], argv[10], argv[11],
      argv[12], argv[13]);
}

value caml_osmg_project_y_tagged(value ys, value py)
{
  mlsize_t n = Wosize_val(ys);
  if (n > 0 && Wosize_val(py) >= n) {
    osmk_project_y_tagged(int_array_cptr(ys, 0), int_array_mptr(py, 0), (uintptr_t)n);
  }
  return Val_unit;
}

value caml_osmg_project_y_tagged_n(value ys, value py, intnat n)
{
  if (n > 0 && (mlsize_t)n <= Wosize_val(ys) && (mlsize_t)n <= Wosize_val(py)) {
    osmk_project_y_tagged(int_array_cptr(ys, 0), int_array_mptr(py, 0), (uintptr_t)n);
  }
  return Val_unit;
}

value caml_osmg_project_y_tagged_n_byte(value ys, value py, value v_n)
{
  return caml_osmg_project_y_tagged_n(ys, py, Long_val(v_n));
}

value caml_osmg_unproj_y_tagged(value py, value out)
{
  mlsize_t n = Wosize_val(py);
  if (n > 0 && Wosize_val(out) >= n) {
    osmk_unproj_y_tagged(int_array_cptr(py, 0), int_array_mptr(out, 0), (uintptr_t)n);
  }
  return Val_unit;
}

value caml_osmg_unproj_y_tagged_sub(value py, value out, intnat dst_off, intnat n)
{
  if (n > 0 && dst_off >= 0 && (mlsize_t)n <= Wosize_val(py)
      && (mlsize_t)(dst_off + n) <= Wosize_val(out)) {
    osmk_unproj_y_tagged(
        int_array_cptr(py, 0),
        int_array_mptr(out, (mlsize_t)dst_off),
        (uintptr_t)n);
  }
  return Val_unit;
}

value caml_osmg_unproj_y_tagged_sub_byte(value py, value out, value v_off, value v_n)
{
  return caml_osmg_unproj_y_tagged_sub(py, out, Long_val(v_off), Long_val(v_n));
}

value caml_osmg_emit_ring_unproj_tagged(
    value xs, value py, intnat base, value idx, value rx, value ry)
{
  mlsize_t n = Wosize_val(idx);
  if (n > 0 && base >= 0 && (mlsize_t)base < Wosize_val(xs)
      && (mlsize_t)base < Wosize_val(py)
      && Wosize_val(rx) >= n && Wosize_val(ry) >= n) {
    osmk_emit_ring_unproj_tagged(
        int_array_cptr(xs, (mlsize_t)base),
        int_array_cptr(py, (mlsize_t)base),
        int_array_cptr(idx, 0),
        int_array_mptr(rx, 0),
        int_array_mptr(ry, 0),
        (uintptr_t)n);
  }
  return Val_unit;
}

value caml_osmg_emit_ring_unproj_tagged_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_emit_ring_unproj_tagged(
      argv[0], argv[1], Long_val(argv[2]), argv[3], argv[4], argv[5]);
}

value caml_osmg_project_grid_tagged(
    value xs, value ys, value gx, value gy,
    double origin_x, double origin_y, double quantum)
{
  mlsize_t n = Wosize_val(xs);
  if (n > 0 && Wosize_val(ys) >= n && Wosize_val(gx) >= n && Wosize_val(gy) >= n) {
    osmk_project_grid_tagged(
        int_array_cptr(xs, 0), int_array_cptr(ys, 0),
        int_array_mptr(gx, 0), int_array_mptr(gy, 0),
        (uintptr_t)n, origin_x, origin_y, quantum);
  }
  return Val_unit;
}

value caml_osmg_project_grid_tagged_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_project_grid_tagged(
      argv[0], argv[1], argv[2], argv[3],
      Double_val(argv[4]), Double_val(argv[5]), Double_val(argv[6]));
}

/* ---- Topology.rings_meet ---- */

intnat caml_osmg_rings_meet(value rings)
{
  mlsize_t nr = Wosize_val(rings);
  if (nr < 2) return 0;
  uintptr_t total = 0;
  for (mlsize_t r = 0; r < nr; r++) {
    value pair = Field(rings, r);
    total += (uintptr_t)Wosize_val(Field(pair, 0));
  }
  if (total < 2) return 0;
  osmk_rings_meet_reset(total);
  for (mlsize_t r = 0; r < nr; r++) {
    value pair = Field(rings, r);
    value xs = Field(pair, 0);
    value ys = Field(pair, 1);
    mlsize_t m = Wosize_val(xs);
    if (m > 0) {
      osmk_rings_meet_push_tagged(
          (uint32_t)r, int_array_cptr(xs, 0), int_array_cptr(ys, 0), (uintptr_t)m);
    }
  }
  return (intnat)osmk_rings_meet_run();
}

value caml_osmg_rings_meet_byte(value rings)
{
  return Val_long(caml_osmg_rings_meet(rings));
}

/* ---- Tri_codec fast walk on int32 Bigarray ---- */

intnat caml_osmg_tri_fast_walk_i32(value tris_ba, intnat off, intnat nt, value masks_arr)
{
  if (nt < 3 || off < 0) return 0;
  intnat dim = Caml_ba_array_val(tris_ba)->dim[0];
  if (off + 3 * nt > dim || (mlsize_t)nt > Wosize_val(masks_arr)) return 0;
  const int32_t *p = (const int32_t *)Caml_ba_data_val(tris_ba) + off;
  return (intnat)osmk_tri_fast_walk_i32(p, (uintptr_t)nt, int_array_mptr(masks_arr, 0));
}

value caml_osmg_tri_fast_walk_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_tri_fast_walk_i32(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3]));
}

/* ---- Tri_codec general encoder (i32 Bigarray & OCaml int array) ---- */

intnat caml_osmg_tri_encode_general_i32(
    value tris_ba, intnat off, intnat n,
    value masks_arr, value walk_offs_arr, value walk_verts_arr)
{
  if (n <= 0 || (n % 3) != 0 || off < 0) return 0;
  intnat nt = n / 3;
  intnat dim = Caml_ba_array_val(tris_ba)->dim[0];
  if (off + n > dim
      || (mlsize_t)nt > Wosize_val(masks_arr)
      || (mlsize_t)(nt + 1) > Wosize_val(walk_offs_arr)
      || (mlsize_t)n > Wosize_val(walk_verts_arr)) {
    return 0;
  }
  const int32_t *p = (const int32_t *)Caml_ba_data_val(tris_ba) + off;
  return (intnat)osmk_tri_encode_general_i32(
      p, (uintptr_t)n,
      int_array_mptr(masks_arr, 0),
      int_array_mptr(walk_offs_arr, 0),
      int_array_mptr(walk_verts_arr, 0));
}

value caml_osmg_tri_encode_general_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_tri_encode_general_i32(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3], argv[4], argv[5]));
}

intnat caml_osmg_tri_encode_general_arr(
    value tris_arr, intnat off, intnat n,
    value masks_arr, value walk_offs_arr, value walk_verts_arr)
{
  if (n <= 0 || (n % 3) != 0 || off < 0) return 0;
  intnat nt = n / 3;
  if ((mlsize_t)(off + n) > Wosize_val(tris_arr)
      || (mlsize_t)nt > Wosize_val(masks_arr)
      || (mlsize_t)(nt + 1) > Wosize_val(walk_offs_arr)
      || (mlsize_t)n > Wosize_val(walk_verts_arr)) {
    return 0;
  }
  return (intnat)osmk_tri_encode_general_tagged(
      int_array_cptr(tris_arr, (mlsize_t)off), (uintptr_t)n,
      int_array_mptr(masks_arr, 0),
      int_array_mptr(walk_offs_arr, 0),
      int_array_mptr(walk_verts_arr, 0));
}

value caml_osmg_tri_encode_general_arr_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_tri_encode_general_arr(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3], argv[4], argv[5]));
}

/* ---- v3 staging slice boxes & fill-check oracle ---- */

intnat caml_osmg_slice_boxes_i32(
    value ixs_ba, value iys_ba, value meta_ba, intnat o_voff, intnat len,
    value bx0, value by0, value bx1, value by1)
{
  if (len <= 0) return 1;
  if (Tag_val(bx0) != Double_array_tag || Tag_val(by0) != Double_array_tag
      || Tag_val(bx1) != Double_array_tag || Tag_val(by1) != Double_array_tag) {
    return 0;
  }
  const int32_t *ixs = (const int32_t *)Caml_ba_data_val(ixs_ba);
  const int32_t *iys = (const int32_t *)Caml_ba_data_val(iys_ba);
  const int32_t *voffs = (const int32_t *)Caml_ba_data_val(meta_ba) + o_voff;
  osmk_slice_boxes_i32(
      ixs, iys, voffs, (uintptr_t)len,
      (double *)bx0, (double *)by0, (double *)bx1, (double *)by1);
  return 1;
}

value caml_osmg_slice_boxes_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_slice_boxes_i32(
      argv[0], argv[1], argv[2], Long_val(argv[3]), Long_val(argv[4]),
      argv[5], argv[6], argv[7], argv[8]));
}

value caml_osmg_check_fill_i32(
    value xs_ba, value ys_ba, intnat v0,
    value parts_ba, intnat p0,
    value polys_ba, intnat polys_is_i32, intnat poly_lo, intnat poly_hi,
    value tris_ba, intnat t0, intnat t1,
    value out_arr)
{
  const int32_t *xs = (const int32_t *)Caml_ba_data_val(xs_ba);
  const int32_t *ys = (const int32_t *)Caml_ba_data_val(ys_ba);
  const int32_t *parts = (const int32_t *)Caml_ba_data_val(parts_ba);
  const uint8_t *polys = (const uint8_t *)Caml_ba_data_val(polys_ba);
  const int32_t *tris = (const int32_t *)Caml_ba_data_val(tris_ba);
  osmk_check_fill_i32(
      xs, ys, (uintptr_t)v0,
      parts, (uintptr_t)p0,
      polys, (int32_t)polys_is_i32, (uintptr_t)poly_lo, (uintptr_t)poly_hi,
      tris, (uintptr_t)t0, (uintptr_t)t1,
      int_array_mptr(out_arr, 0));
  return Val_unit;
}

value caml_osmg_check_fill_i32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_check_fill_i32(
      argv[0], argv[1], Long_val(argv[2]),
      argv[3], Long_val(argv[4]),
      argv[5], Long_val(argv[6]), Long_val(argv[7]), Long_val(argv[8]),
      argv[9], Long_val(argv[10]), Long_val(argv[11]),
      argv[12]);
}

intnat caml_osmg_triangulate_single_ring_i32(
    value xs_ba, value ys_ba, intnat base, intnat len, value out_ba, intnat pos)
{
  if (len < 3) return 0;
  const int32_t *xs = (const int32_t *)Caml_ba_data_val(xs_ba) + base;
  const int32_t *ys = (const int32_t *)Caml_ba_data_val(ys_ba) + base;
  int32_t *out = (int32_t *)Caml_ba_data_val(out_ba) + pos;
  intnat cap = (intnat)Caml_ba_array_val(out_ba)->dim[0] - pos;
  if (cap < 0) cap = 0;
  return (intnat)osmk_triangulate_single_ring_i32(
      xs, ys, (uintptr_t)len, out, (uintptr_t)cap);
}

value caml_osmg_triangulate_single_ring_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmg_triangulate_single_ring_i32(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]),
      argv[4], Long_val(argv[5])));
}

intnat caml_osmg_triangulate_drain_i32(value out_ba, intnat pos)
{
  int32_t *out = (int32_t *)Caml_ba_data_val(out_ba) + pos;
  intnat cap = (intnat)Caml_ba_array_val(out_ba)->dim[0] - pos;
  if (cap < 0) cap = 0;
  return (intnat)osmk_triangulate_drain_i32(out, (uintptr_t)cap);
}

value caml_osmg_triangulate_drain_i32_byte(value out_ba, value pos)
{
  return Val_long(caml_osmg_triangulate_drain_i32(out_ba, Long_val(pos)));
}

value caml_osmg_v3_pack_group_points_i32(
    value order_arr, intnat g0, intnat g1, intnat f0_grp,
    intnat oxq, intnat oyq, intnat layout_code, intnat raw_ring_parts,
    value cm_ba, intnat cs,
    value c_ixs_ba, value c_iys_ba, value c_parts_ba,
    value anchors_arr, value deltas_arr, value part_lens_arr,
    intnat p_start, intnat dl_start, intnat pl_start,
    value out_state_arr)
{
  osmk_v3_pack_group_points_i32(
      int_array_cptr(order_arr, 0), (uintptr_t)g0, (uintptr_t)g1, (uintptr_t)f0_grp,
      (int64_t)oxq, (int64_t)oyq, (int32_t)layout_code, (int32_t)raw_ring_parts,
      (const int32_t *)Caml_ba_data_val(cm_ba), (uintptr_t)cs,
      (const int32_t *)Caml_ba_data_val(c_ixs_ba),
      (const int32_t *)Caml_ba_data_val(c_iys_ba),
      (const int32_t *)Caml_ba_data_val(c_parts_ba),
      int_array_mptr(anchors_arr, 0),
      int_array_mptr(deltas_arr, 0),
      int_array_mptr(part_lens_arr, 0),
      (uintptr_t)p_start, (uintptr_t)dl_start, (uintptr_t)pl_start,
      int_array_mptr(out_state_arr, 0));
  return Val_unit;
}

value caml_osmg_v3_pack_group_points_i32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_v3_pack_group_points_i32(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), Long_val(argv[3]),
      Long_val(argv[4]), Long_val(argv[5]), Long_val(argv[6]), Long_val(argv[7]),
      argv[8], Long_val(argv[9]),
      argv[10], argv[11], argv[12],
      argv[13], argv[14], argv[15],
      Long_val(argv[16]), Long_val(argv[17]), Long_val(argv[18]),
      argv[19]);
}

/* ---- Runtime-lock-releasing variants for large geometries (prevents STW stalls) ---- */

value caml_osmg_triangulate_single_ring_i32_rel(
    value xs_ba, value ys_ba, value v_base, value v_len, value out_ba, value v_pos)
{
  CAMLparam3(xs_ba, ys_ba, out_ba);
  intnat base = Long_val(v_base);
  intnat len = Long_val(v_len);
  intnat pos = Long_val(v_pos);
  if (len < 3) CAMLreturn(Val_long(0));
  const int32_t *xs = (const int32_t *)Caml_ba_data_val(xs_ba) + base;
  const int32_t *ys = (const int32_t *)Caml_ba_data_val(ys_ba) + base;
  int32_t *out = (int32_t *)Caml_ba_data_val(out_ba) + pos;
  intnat cap = (intnat)Caml_ba_array_val(out_ba)->dim[0] - pos;
  if (cap < 0) cap = 0;
  caml_release_runtime_system();
  intptr_t r = osmk_triangulate_single_ring_i32(xs, ys, (uintptr_t)len, out, (uintptr_t)cap);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmg_triangulate_single_ring_i32_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_triangulate_single_ring_i32_rel(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

value caml_osmg_triangulate_polygon_sub_rel(
    value xs, value ys, value v_base, value v_n_verts, value rings, value v_offset)
{
  CAMLparam3(xs, ys, rings);
  intnat base = Long_val(v_base);
  intnat n_verts = Long_val(v_n_verts);
  intnat offset = Long_val(v_offset);
  intnat xs_dim = Caml_ba_array_val(xs)->dim[0];
  intnat ys_dim = Caml_ba_array_val(ys)->dim[0];
  mlsize_t n_rings_p1 = Wosize_val(rings);
  if (base < 0 || n_verts < 3 || base + n_verts > xs_dim || base + n_verts > ys_dim
      || n_rings_p1 < 2)
    CAMLreturn(Val_long(0));
  intptr_t stack_rings[64];
  intptr_t *rings_copy = (n_rings_p1 <= 64)
      ? stack_rings
      : (intptr_t *)malloc(n_rings_p1 * sizeof(intptr_t));
  if (!rings_copy) CAMLreturn(Val_long(0));
  memcpy(rings_copy, int_array_cptr(rings, 0), n_rings_p1 * sizeof(intptr_t));
  const int32_t *px = (const int32_t *)Caml_ba_data_val(xs) + base;
  const int32_t *py = (const int32_t *)Caml_ba_data_val(ys) + base;
  caml_release_runtime_system();
  intptr_t r = osmk_triangulate_polygon(
      px, py, (uintptr_t)n_verts, rings_copy, (uintptr_t)n_rings_p1,
      (intptr_t)offset, NULL, 0);
  caml_acquire_runtime_system();
  if (rings_copy != stack_rings) free(rings_copy);
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmg_triangulate_polygon_sub_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_triangulate_polygon_sub_rel(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

value caml_osmg_ring_self_intersects_i32_rel(value xs, value ys, value v_budget)
{
  CAMLparam2(xs, ys);
  intnat n0 = Caml_ba_array_val(xs)->dim[0];
  if (n0 < 3) CAMLreturn(Val_long(0));
  int64_t budget = (int64_t)Long_val(v_budget);
  const int32_t *px = (const int32_t *)Caml_ba_data_val(xs);
  const int32_t *py = (const int32_t *)Caml_ba_data_val(ys);
  caml_release_runtime_system();
  int32_t r = osmk_ring_self_intersects_i32(px, py, (uintptr_t)n0, budget);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmg_simplify_line_rel(value xs, value ys, value v_tol2, value out_arr)
{
  CAMLparam3(xs, ys, out_arr);
  intnat n = Caml_ba_array_val(xs)->dim[0];
  if (n <= 0) CAMLreturn(Val_long(0));
  double tol2 = Double_val(v_tol2);
  intptr_t *tmp = (intptr_t *)malloc((size_t)n * sizeof(intptr_t));
  if (!tmp) CAMLreturn(Val_long(0));
  const int32_t *px = (const int32_t *)Caml_ba_data_val(xs);
  const int32_t *py = (const int32_t *)Caml_ba_data_val(ys);
  caml_release_runtime_system();
  uintptr_t k = osmk_simplify_line(px, py, (uintptr_t)n, tol2, tmp);
  caml_acquire_runtime_system();
  mlsize_t out_len = Wosize_val(out_arr);
  if (k > (uintptr_t)out_len) k = (uintptr_t)out_len;
  if (k > 0) memcpy(int_array_mptr(out_arr, 0), tmp, k * sizeof(intptr_t));
  free(tmp);
  CAMLreturn(Val_long((intnat)k));
}

value caml_osmg_simplify_ring_rel(
    value xs, value ys, value v_tol2, value v_keep_min, value out_arr)
{
  CAMLparam3(xs, ys, out_arr);
  intnat n = Caml_ba_array_val(xs)->dim[0];
  if (n < 3) CAMLreturn(Val_long(0));
  double tol2 = Double_val(v_tol2);
  int32_t keep_min = (int32_t)Long_val(v_keep_min);
  intptr_t *tmp = (intptr_t *)malloc((size_t)n * sizeof(intptr_t));
  if (!tmp) CAMLreturn(Val_long(0));
  const int32_t *px = (const int32_t *)Caml_ba_data_val(xs);
  const int32_t *py = (const int32_t *)Caml_ba_data_val(ys);
  caml_release_runtime_system();
  uintptr_t k = osmk_simplify_ring(px, py, (uintptr_t)n, tol2, keep_min, tmp);
  caml_acquire_runtime_system();
  mlsize_t out_len = Wosize_val(out_arr);
  if (k > (uintptr_t)out_len) k = (uintptr_t)out_len;
  if (k > 0) memcpy(int_array_mptr(out_arr, 0), tmp, k * sizeof(intptr_t));
  free(tmp);
  CAMLreturn(Val_long((intnat)k));
}

value caml_osmg_polylabel_search_rel(
    value xs, value ys, value rings, value v_ox, value v_oy,
    value v_w, value v_hgt, value v_gx, value v_gy, value v_precision, value out_xy)
{
  CAMLparam4(xs, ys, rings, out_xy);
  intnat n_verts = Caml_ba_array_val(xs)->dim[0];
  mlsize_t n_rings_p1 = Wosize_val(rings);
  int64_t ox = (int64_t)Long_val(v_ox);
  int64_t oy = (int64_t)Long_val(v_oy);
  double w = Double_val(v_w);
  double hgt = Double_val(v_hgt);
  double gx = Double_val(v_gx);
  double gy = Double_val(v_gy);
  double precision = Double_val(v_precision);
  double res[2] = { gx, gy };
  if (n_verts > 0 && n_rings_p1 >= 2) {
    intptr_t stack_rings[64];
    intptr_t *rings_copy = (n_rings_p1 <= 64)
        ? stack_rings
        : (intptr_t *)malloc(n_rings_p1 * sizeof(intptr_t));
    if (rings_copy) {
      memcpy(rings_copy, int_array_cptr(rings, 0), n_rings_p1 * sizeof(intptr_t));
      const int32_t *px = (const int32_t *)Caml_ba_data_val(xs);
      const int32_t *py = (const int32_t *)Caml_ba_data_val(ys);
      caml_release_runtime_system();
      osmk_polylabel_search(
          px, py, (uintptr_t)n_verts, rings_copy, (uintptr_t)n_rings_p1,
          ox, oy, w, hgt, gx, gy, precision, res);
      caml_acquire_runtime_system();
      if (rings_copy != stack_rings) free(rings_copy);
    }
  }
  Store_double_field(out_xy, 0, res[0]);
  Store_double_field(out_xy, 1, res[1]);
  CAMLreturn(Val_unit);
}

value caml_osmg_polylabel_search_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_polylabel_search_rel(
      argv[0], argv[1], argv[2], argv[3], argv[4],
      argv[5], argv[6], argv[7], argv[8], argv[9], argv[10]);
}

value caml_osmg_polylabel_tagged_rel(
    value xs, value ys, value rings, value v_r0, value v_r1,
    value v_precision, value out_xy, value out_dist)
{
  CAMLparam5(xs, ys, rings, out_xy, out_dist);
  mlsize_t n_xs = Wosize_val(xs);
  mlsize_t n_ys = Wosize_val(ys);
  mlsize_t n_verts = n_xs < n_ys ? n_xs : n_ys;
  mlsize_t n_rings_p1 = Wosize_val(rings);
  intnat r0 = Long_val(v_r0);
  intnat r1 = Long_val(v_r1);
  double precision = Double_val(v_precision);
  int64_t res_xy[2] = { 0, 0 };
  double res_d = 0.0;
  if (n_verts > 0 && r0 >= 0 && r1 > r0
      && (mlsize_t)r1 < n_rings_p1) {
    intnat v0 = Long_val(Field(rings, r0));
    intnat v1 = Long_val(Field(rings, r1));
    mlsize_t nv = (v1 > v0 && v0 >= 0 && (mlsize_t)v1 <= n_verts)
                      ? (mlsize_t)(v1 - v0)
                      : 0;
    mlsize_t nr_p1 = (mlsize_t)(r1 - r0 + 1);
    if (nv > 0) {
      intptr_t *tx = (intptr_t *)malloc(nv * sizeof(intptr_t));
      intptr_t *ty = (intptr_t *)malloc(nv * sizeof(intptr_t));
      intptr_t stack_rings[64];
      intptr_t *tr = (nr_p1 <= 64)
                         ? stack_rings
                         : (intptr_t *)malloc(nr_p1 * sizeof(intptr_t));
      if (tx && ty && tr) {
        memcpy(tx, int_array_cptr(xs, (mlsize_t)v0), nv * sizeof(intptr_t));
        memcpy(ty, int_array_cptr(ys, (mlsize_t)v0), nv * sizeof(intptr_t));
        for (mlsize_t k = 0; k < nr_p1; k++) {
          intnat rk = Long_val(Field(rings, r0 + (intnat)k)) - v0;
          tr[k] = (intptr_t)Val_long(rk);
        }
        caml_release_runtime_system();
        osmk_polylabel_tagged(
            tx, ty, (uintptr_t)nv, tr, (uintptr_t)nr_p1,
            0, (uintptr_t)(nr_p1 - 1), precision, res_xy, &res_d);
        caml_acquire_runtime_system();
      } else {
        osmk_polylabel_tagged(
            int_array_cptr(xs, 0), int_array_cptr(ys, 0), (uintptr_t)n_verts,
            int_array_cptr(rings, 0), (uintptr_t)n_rings_p1,
            (uintptr_t)r0, (uintptr_t)r1, precision, res_xy, &res_d);
      }
      free(tx);
      free(ty);
      if (tr != stack_rings) free(tr);
    }
  }
  Field(out_xy, 0) = Val_long((intnat)res_xy[0]);
  Field(out_xy, 1) = Val_long((intnat)res_xy[1]);
  Store_double_field(out_dist, 0, res_d);
  CAMLreturn(Val_unit);
}

value caml_osmg_polylabel_tagged_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_polylabel_tagged_rel(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5], argv[6], argv[7]);
}

value caml_osmg_ring_self_intersects_tagged_rel(value xs, value ys, value v_n, value v_budget)
{
  CAMLparam2(xs, ys);
  intnat n = Long_val(v_n);
  if (n < 3) CAMLreturn(Val_long(0));
  int64_t budget = (int64_t)Long_val(v_budget);
  intptr_t *tx = (intptr_t *)malloc((size_t)n * sizeof(intptr_t));
  intptr_t *ty = (intptr_t *)malloc((size_t)n * sizeof(intptr_t));
  if (!tx || !ty) {
    free(tx);
    free(ty);
    int32_t r = osmk_ring_self_intersects_tagged(
        int_array_cptr(xs, 0), int_array_cptr(ys, 0), (uintptr_t)n, budget);
    CAMLreturn(Val_long((intnat)r));
  }
  memcpy(tx, int_array_cptr(xs, 0), (size_t)n * sizeof(intptr_t));
  memcpy(ty, int_array_cptr(ys, 0), (size_t)n * sizeof(intptr_t));
  caml_release_runtime_system();
  int32_t r = osmk_ring_self_intersects_tagged(tx, ty, (uintptr_t)n, budget);
  caml_acquire_runtime_system();
  free(tx);
  free(ty);
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmg_clip_ring_x_rel(value xs, value ys, value v_xmin, value v_xmax)
{
  CAMLparam2(xs, ys);
  intnat n = Caml_ba_array_val(xs)->dim[0];
  if (n < 3) CAMLreturn(Val_long(0));
  int64_t xmin = (int64_t)Long_val(v_xmin);
  int64_t xmax = (int64_t)Long_val(v_xmax);
  const int32_t *px = (const int32_t *)Caml_ba_data_val(xs);
  const int32_t *py = (const int32_t *)Caml_ba_data_val(ys);
  caml_release_runtime_system();
  uintptr_t r = osmk_clip_ring_x(px, py, (uintptr_t)n, xmin, xmax);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmg_clip_ring_full_rel(value cxs, value cys, value rect)
{
  CAMLparam3(cxs, cys, rect);
  intnat cn = Caml_ba_array_val(cxs)->dim[0];
  if (cn < 3) CAMLreturn(Val_long(0));
  int64_t xmin = (int64_t)Long_val(Field(rect, 0));
  int64_t ymin = (int64_t)Long_val(Field(rect, 1));
  int64_t xmax = (int64_t)Long_val(Field(rect, 2));
  int64_t ymax = (int64_t)Long_val(Field(rect, 3));
  const int32_t *px = (const int32_t *)Caml_ba_data_val(cxs);
  const int32_t *py = (const int32_t *)Caml_ba_data_val(cys);
  caml_release_runtime_system();
  intptr_t r = osmk_clip_ring_full(px, py, (uintptr_t)cn, xmin, ymin, xmax, ymax, NULL, NULL, 0);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmg_rings_meet_rel(value rings)
{
  CAMLparam1(rings);
  mlsize_t nr = Wosize_val(rings);
  if (nr < 2) CAMLreturn(Val_long(0));
  uintptr_t total = 0;
  for (mlsize_t r = 0; r < nr; r++) {
    value pair = Field(rings, r);
    total += (uintptr_t)Wosize_val(Field(pair, 0));
  }
  if (total < 2) CAMLreturn(Val_long(0));
  osmk_rings_meet_reset(total);
  for (mlsize_t r = 0; r < nr; r++) {
    value pair = Field(rings, r);
    value xs = Field(pair, 0);
    value ys = Field(pair, 1);
    mlsize_t m = Wosize_val(xs);
    if (m > 0) {
      osmk_rings_meet_push_tagged(
          (uint32_t)r, int_array_cptr(xs, 0), int_array_cptr(ys, 0), (uintptr_t)m);
    }
  }
  caml_release_runtime_system();
  int32_t res = osmk_rings_meet_run();
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)res));
}

value caml_osmg_tier_snap_single_i32_rel(
    value lons_ba, value v_l0, value lats_ba, value v_t0, value v_nv_in,
    value v_origin_x, value v_origin_y, value v_quantum,
    value v_flags, value v_cx, value v_cy, value v_gcell,
    value out_x, value out_y)
{
  CAMLparam4(lons_ba, lats_ba, out_x, out_y);
  intnat l0 = Long_val(v_l0);
  intnat t0 = Long_val(v_t0);
  intnat nv_in = Long_val(v_nv_in);
  if (nv_in <= 0) CAMLreturn(Val_long(0));
  intnat ldim = Caml_ba_array_val(lons_ba)->dim[0];
  intnat tdim = Caml_ba_array_val(lats_ba)->dim[0];
  if (l0 < 0 || t0 < 0 || l0 + nv_in > ldim || t0 + nv_in > tdim) CAMLreturn(Val_long(0));
  if ((mlsize_t)nv_in > Wosize_val(out_x) || (mlsize_t)nv_in > Wosize_val(out_y))
    CAMLreturn(Val_long(0));
  double origin_x = Double_val(v_origin_x);
  double origin_y = Double_val(v_origin_y);
  double quantum = Double_val(v_quantum);
  uint32_t flags = (uint32_t)Long_val(v_flags);
  int64_t cx = (int64_t)Long_val(v_cx);
  int64_t cy = (int64_t)Long_val(v_cy);
  int64_t gcell = (int64_t)Long_val(v_gcell);
  intptr_t *tx = (intptr_t *)malloc((size_t)nv_in * sizeof(intptr_t));
  intptr_t *ty = (intptr_t *)malloc((size_t)nv_in * sizeof(intptr_t));
  const int32_t *pl = (const int32_t *)Caml_ba_data_val(lons_ba) + l0;
  const int32_t *pt = (const int32_t *)Caml_ba_data_val(lats_ba) + t0;
  if (!tx || !ty) {
    free(tx);
    free(ty);
    intptr_t r = osmk_tier_snap_single_i32(
        pl, pt, (uintptr_t)nv_in, origin_x, origin_y, quantum, flags, cx, cy, gcell,
        int_array_mptr(out_x, 0), int_array_mptr(out_y, 0));
    CAMLreturn(Val_long((intnat)r));
  }
  caml_release_runtime_system();
  intptr_t r = osmk_tier_snap_single_i32(
      pl, pt, (uintptr_t)nv_in, origin_x, origin_y, quantum, flags, cx, cy, gcell, tx, ty);
  caml_acquire_runtime_system();
  if ((r & 1) != 0) {
    size_t n = (size_t)(r >> 3);
    if (n > (size_t)nv_in) n = (size_t)nv_in;
    if (n > 0) {
      memcpy(int_array_mptr(out_x, 0), tx, n * sizeof(intptr_t));
      memcpy(int_array_mptr(out_y, 0), ty, n * sizeof(intptr_t));
    }
  }
  free(tx);
  free(ty);
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmg_tier_snap_single_i32_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmg_tier_snap_single_i32_rel(
      argv[0], argv[1], argv[2], argv[3], argv[4],
      argv[5], argv[6], argv[7],
      argv[8], argv[9], argv[10], argv[11],
      argv[12], argv[13]);
}
