fn parse_color(line: !Text(256)): bool = let
  val () = u->cur_r := (if g0float_lt(a, 0.0f) then 0.0f else if g0float_gt(a, 1.0f) then 1.0f else a)
in true end
val tips = @{cname= "opaque_multiply", name= "Opacity multiply", constant= 0, tooltip= "This gets multiplied with opaque. You should only change the pressure input of this setting. Use opaque instead."}
val g_blank = @{brush= ~1, mode= DrawPaint(), layer= ~1, cam_x= 0.0f, cam_y= 0.0f, zoom= 1.0f, last_mouse_x= 0.0f}: canvas_state_record
val caps = (cap_mint{KIND_LOG,0}(), cap_mint{KIND_CLOCK,0}(), cap_mint{KIND_FS,0}(), cap_mint{KIND_X,0}() | ())
fn init_palette_colors(p: arrayref(float, 36)): void = {
  val () = pal_init_put(p, 0, 0.0f, 0.0f, 0.0f)
}
extern fun widgets_render(gio: !GL_IO | sx: float, sy: float, sw: float, sh: float): void = "ext#widgets_render"
fun minepaint_brush_claim(raw: int): [ok:bool][b:nat | b < BRUSH_CAP] (option_v(BRUSH_LIVE(b), ok) | bool(ok), int(b)) = "ext#minepaint_brush_claim"
val w = st->win_w-st->sidebar_w+2*(a-b)
fn f(gio: !GL_IO | is_erasing: int): void =
  if is_erasing > 0 then (glBlendFunc(gio | GL_ZERO, GL_ONE_MINUS_SRC_ALPHA); glColor4f(gio | 0.0f, 0.0f, 0.0f, 1.0f))
  else (glBlendFunc(gio | GL_ONE, GL_ONE_MINUS_SRC_ALPHA); glColor4f(gio | brush_r, brush_g, brush_b, 1.0f))
fn g(u: ref(S), a: float): void = if a > 0.0f then (u->val0 := a; true) else (u->val1 := a; false)
