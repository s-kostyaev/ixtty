#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <vterm.h>

#define IXTTY_MAX_OUTBUF (256 * 1024)
#define IXTTY_MAX_TITLE  1024

typedef struct {
  VTerm *vt;
  VTermState *state;
  VTermScreen *screen;
  int rows;
  int cols;
  int alt_screen;
  int cursor_visible;
  int mouse_mode;
  int bell_count;

  char *title;
  size_t title_len;
  size_t title_cap;

  char *out_buf;
  size_t out_len;
  size_t out_cap;

  char **sb_lines;
  int sb_cap;
  int sb_head;
  int sb_count;
  int sb_total_pushed;
} ixtty_vterm_t;

#define Vterm_val(v) (*((ixtty_vterm_t **)Data_custom_val(v)))

static size_t utf8_encode(uint32_t cp, char out[4]) {
  if (cp <= 0x7F) {
    out[0] = (char)cp;
    return 1;
  } else if (cp <= 0x7FF) {
    out[0] = (char)(0xC0 | (cp >> 6));
    out[1] = (char)(0x80 | (cp & 0x3F));
    return 2;
  } else if (cp <= 0xFFFF) {
    out[0] = (char)(0xE0 | (cp >> 12));
    out[1] = (char)(0x80 | ((cp >> 6) & 0x3F));
    out[2] = (char)(0x80 | (cp & 0x3F));
    return 3;
  } else if (cp <= 0x10FFFF) {
    out[0] = (char)(0xF0 | (cp >> 18));
    out[1] = (char)(0x80 | ((cp >> 12) & 0x3F));
    out[2] = (char)(0x80 | ((cp >> 6) & 0x3F));
    out[3] = (char)(0x80 | (cp & 0x3F));
    return 4;
  }
  return 0;
}

static void outbuf_append(ixtty_vterm_t *h, const char *s, size_t len) {
  if (!h || !s || len == 0) return;
  if (h->out_len >= IXTTY_MAX_OUTBUF) return;
  if (len > IXTTY_MAX_OUTBUF - h->out_len) {
    len = IXTTY_MAX_OUTBUF - h->out_len;
  }
  if (h->out_len + len > h->out_cap) {
    size_t new_cap = h->out_cap ? h->out_cap * 2 : 1024;
    while (new_cap < h->out_len + len) new_cap *= 2;
    if (new_cap > IXTTY_MAX_OUTBUF) new_cap = IXTTY_MAX_OUTBUF;
    char *nb = (char *)realloc(h->out_buf, new_cap);
    if (!nb) return;
    h->out_buf = nb;
    h->out_cap = new_cap;
  }
  memcpy(h->out_buf + h->out_len, s, len);
  h->out_len += len;
}

static void on_output(const char *s, size_t len, void *user) {
  outbuf_append((ixtty_vterm_t *)user, s, len);
}

static void sb_clear_internal(ixtty_vterm_t *h) {
  if (!h || !h->sb_lines) return;
  for (int i = 0; i < h->sb_cap; i++) {
    free(h->sb_lines[i]);
    h->sb_lines[i] = NULL;
  }
  h->sb_head = 0;
  h->sb_count = 0;
}

static int on_sb_pushline(int cols, const VTermScreenCell *cells, void *user) {
  ixtty_vterm_t *h = (ixtty_vterm_t *)user;
  if (!h || h->sb_cap <= 0 || !h->sb_lines) return 0;

  size_t cap = (size_t)(cols > 0 ? cols : 1) * 4 * VTERM_MAX_CHARS_PER_CELL + 16;
  char *buf = (char *)malloc(cap);
  if (!buf) return 0;

  size_t pos = 0;
  for (int c = 0; c < cols; ) {
    const VTermScreenCell *cell = &cells[c];
    if (cell->chars[0] == 0) {
      if (pos + 1 < cap) buf[pos++] = ' ';
    } else {
      for (int k = 0; k < VTERM_MAX_CHARS_PER_CELL && cell->chars[k] != 0; k++) {
        char tmp[4];
        size_t n = utf8_encode(cell->chars[k], tmp);
        if (pos + n < cap) {
          memcpy(buf + pos, tmp, n);
          pos += n;
        }
      }
    }
    int step = cell->width > 0 ? cell->width : 1;
    c += step;
  }
  while (pos > 0 && buf[pos - 1] == ' ') {
    pos--;
  }
  buf[pos] = '\0';

  char *shrunk = (char *)realloc(buf, pos + 1);
  if (shrunk) buf = shrunk;

  int idx;
  if (h->sb_count < h->sb_cap) {
    idx = (h->sb_head + h->sb_count) % h->sb_cap;
    h->sb_count++;
  } else {
    idx = h->sb_head;
    free(h->sb_lines[idx]);
    h->sb_head = (h->sb_head + 1) % h->sb_cap;
  }
  h->sb_lines[idx] = buf;
  h->sb_total_pushed++;
  return 1;
}

static int on_sb_clear(void *user) {
  sb_clear_internal((ixtty_vterm_t *)user);
  return 1;
}

static int on_settermprop(VTermProp prop, VTermValue *val, void *user) {
  ixtty_vterm_t *h = (ixtty_vterm_t *)user;
  if (!h || !val) return 0;
  switch (prop) {
  case VTERM_PROP_ALTSCREEN:
    h->alt_screen = val->boolean ? 1 : 0;
    return 1;
  case VTERM_PROP_CURSORVISIBLE:
    h->cursor_visible = val->boolean ? 1 : 0;
    return 1;
  case VTERM_PROP_MOUSE:
    h->mouse_mode = val->number;
    return 1;
  case VTERM_PROP_TITLE: {
#if defined(VTERM_VERSION_MAJOR) && ((VTERM_VERSION_MAJOR > 0) || (VTERM_VERSION_MINOR >= 3))
    if (val->string.initial) {
      h->title_len = 0;
    }
    size_t add = val->string.len;
    if (h->title_len < IXTTY_MAX_TITLE) {
      if (add > IXTTY_MAX_TITLE - h->title_len) {
        add = IXTTY_MAX_TITLE - h->title_len;
      }
      if (h->title_len + add + 1 > h->title_cap) {
        size_t nc = h->title_len + add + 64;
        if (nc > IXTTY_MAX_TITLE + 1) nc = IXTTY_MAX_TITLE + 1;
        char *nt = (char *)realloc(h->title, nc);
        if (nt) {
          h->title = nt;
          h->title_cap = nc;
        }
      }
      if (h->title && h->title_len + add + 1 <= h->title_cap) {
        memcpy(h->title + h->title_len, val->string.str, add);
        h->title_len += add;
        h->title[h->title_len] = '\0';
      }
    }
#else
    if (val->string) {
      size_t add = strlen(val->string);
      if (add > IXTTY_MAX_TITLE) add = IXTTY_MAX_TITLE;
      char *nt = (char *)realloc(h->title, add + 1);
      if (nt) {
        h->title = nt;
        h->title_cap = add + 1;
        memcpy(h->title, val->string, add);
        h->title[add] = '\0';
        h->title_len = add;
      }
    }
#endif
    return 1;
  }
  default:
    return 0;
  }
}

static int on_bell(void *user) {
  ixtty_vterm_t *h = (ixtty_vterm_t *)user;
  if (h) h->bell_count++;
  return 1;
}

static const VTermScreenCallbacks screen_callbacks = {
  .damage = NULL,
  .moverect = NULL,
  .movecursor = NULL,
  .settermprop = on_settermprop,
  .bell = on_bell,
  .resize = NULL,
  .sb_pushline = on_sb_pushline,
  .sb_popline = NULL,
  .sb_clear = on_sb_clear,
};

static void ixtty_vterm_finalize(value v) {
  ixtty_vterm_t *h = Vterm_val(v);
  if (!h) return;
  if (h->vt) {
    vterm_free(h->vt);
    h->vt = NULL;
  }
  free(h->title);
  free(h->out_buf);
  sb_clear_internal(h);
  free(h->sb_lines);
  free(h);
  Vterm_val(v) = NULL;
}

static struct custom_operations ixtty_vterm_ops = {
  "ixtty.vterm",
  ixtty_vterm_finalize,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default
};

CAMLprim value ixtty_vterm_create(value v_rows, value v_cols, value v_sb_cap) {
  CAMLparam3(v_rows, v_cols, v_sb_cap);
  CAMLlocal1(res);

  int rows = Int_val(v_rows);
  int cols = Int_val(v_cols);
  int sb_cap = Int_val(v_sb_cap);
  if (rows < 1) rows = 1;
  if (cols < 1) cols = 1;
  if (sb_cap < 0) sb_cap = 0;

  ixtty_vterm_t *h = (ixtty_vterm_t *)calloc(1, sizeof(ixtty_vterm_t));
  if (!h) caml_failwith("ixtty_vterm_create: out of memory");

  h->vt = vterm_new(rows, cols);
  if (!h->vt) {
    free(h);
    caml_failwith("ixtty_vterm_create: vterm_new failed");
  }
  h->rows = rows;
  h->cols = cols;
  h->cursor_visible = 1;
  h->sb_cap = sb_cap;
  if (sb_cap > 0) {
    h->sb_lines = (char **)calloc((size_t)sb_cap, sizeof(char *));
  }

  vterm_set_utf8(h->vt, 1);
  vterm_output_set_callback(h->vt, on_output, h);

  h->state = vterm_obtain_state(h->vt);
  h->screen = vterm_obtain_screen(h->vt);
  vterm_screen_enable_altscreen(h->screen, 1);
#if defined(VTERM_VERSION_MAJOR) && ((VTERM_VERSION_MAJOR > 0) || (VTERM_VERSION_MINOR >= 3))
  vterm_screen_enable_reflow(h->screen, true);
#endif
  vterm_screen_set_callbacks(h->screen, &screen_callbacks, h);
  vterm_screen_reset(h->screen, 1);

  res = caml_alloc_custom_mem(&ixtty_vterm_ops, sizeof(ixtty_vterm_t *), 64 * 1024);
  Vterm_val(res) = h;
  CAMLreturn(res);
}

CAMLprim value ixtty_vterm_feed(value v_h, value v_bytes) {
  CAMLparam2(v_h, v_bytes);
  ixtty_vterm_t *h = Vterm_val(v_h);
  if (!h || !h->vt) caml_failwith("ixtty_vterm_feed: invalid handle");
  mlsize_t len = caml_string_length(v_bytes);
  if (len > 0) {
    vterm_input_write(h->vt, String_val(v_bytes), (size_t)len);
    vterm_screen_flush_damage(h->screen);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value ixtty_vterm_drain_output(value v_h) {
  CAMLparam1(v_h);
  CAMLlocal1(res);
  ixtty_vterm_t *h = Vterm_val(v_h);
  if (!h) caml_failwith("ixtty_vterm_drain_output: invalid handle");
  res = caml_alloc_initialized_string(h->out_len, h->out_buf ? h->out_buf : "");
  h->out_len = 0;
  CAMLreturn(res);
}

CAMLprim value ixtty_vterm_resize(value v_h, value v_rows, value v_cols) {
  CAMLparam3(v_h, v_rows, v_cols);
  ixtty_vterm_t *h = Vterm_val(v_h);
  if (!h || !h->vt) caml_failwith("ixtty_vterm_resize: invalid handle");
  int rows = Int_val(v_rows);
  int cols = Int_val(v_cols);
  if (rows < 1) rows = 1;
  if (cols < 1) cols = 1;
  vterm_set_size(h->vt, rows, cols);
  vterm_screen_flush_damage(h->screen);
  h->rows = rows;
  h->cols = cols;
  CAMLreturn(Val_unit);
}

CAMLprim value ixtty_vterm_key(value v_h, value v_key, value v_mods) {
  CAMLparam3(v_h, v_key, v_mods);
  ixtty_vterm_t *h = Vterm_val(v_h);
  if (!h || !h->vt) caml_failwith("ixtty_vterm_key: invalid handle");
  vterm_keyboard_key(h->vt, (VTermKey)Int_val(v_key), (VTermModifier)Int_val(v_mods));
  CAMLreturn(Val_unit);
}

CAMLprim value ixtty_vterm_unichar(value v_h, value v_cp, value v_mods) {
  CAMLparam3(v_h, v_cp, v_mods);
  ixtty_vterm_t *h = Vterm_val(v_h);
  if (!h || !h->vt) caml_failwith("ixtty_vterm_unichar: invalid handle");
  vterm_keyboard_unichar(h->vt, (uint32_t)Int_val(v_cp), (VTermModifier)Int_val(v_mods));
  CAMLreturn(Val_unit);
}

CAMLprim value ixtty_vterm_paste(value v_h, value v_text) {
  CAMLparam2(v_h, v_text);
  ixtty_vterm_t *h = Vterm_val(v_h);
  if (!h || !h->vt) caml_failwith("ixtty_vterm_paste: invalid handle");
  vterm_keyboard_start_paste(h->vt);
  outbuf_append(h, String_val(v_text), (size_t)caml_string_length(v_text));
  vterm_keyboard_end_paste(h->vt);
  CAMLreturn(Val_unit);
}

CAMLprim value ixtty_vterm_meta(value v_h) {
  CAMLparam1(v_h);
  CAMLlocal2(res, v_title);
  ixtty_vterm_t *h = Vterm_val(v_h);
  if (!h || !h->vt) caml_failwith("ixtty_vterm_meta: invalid handle");

  VTermPos cur;
  vterm_state_get_cursorpos(h->state, &cur);
  int rows = 0, cols = 0;
  vterm_get_size(h->vt, &rows, &cols);
  v_title = caml_alloc_initialized_string(h->title_len, h->title ? h->title : "");

  res = caml_alloc_tuple(11);
  Store_field(res, 0, Val_int(rows));
  Store_field(res, 1, Val_int(cols));
  Store_field(res, 2, Val_int(cur.row));
  Store_field(res, 3, Val_int(cur.col));
  Store_field(res, 4, Val_bool(h->cursor_visible));
  Store_field(res, 5, Val_bool(h->alt_screen));
  Store_field(res, 6, v_title);
  Store_field(res, 7, Val_int(h->mouse_mode));
  Store_field(res, 8, Val_int(h->bell_count));
  Store_field(res, 9, Val_int(h->sb_count));
  Store_field(res, 10, Val_int(h->sb_total_pushed));
  CAMLreturn(res);
}

CAMLprim value ixtty_vterm_get_cell(value v_h, value v_row, value v_col) {
  CAMLparam3(v_h, v_row, v_col);
  CAMLlocal2(res, v_text);
  ixtty_vterm_t *h = Vterm_val(v_h);
  if (!h || !h->screen) caml_failwith("ixtty_vterm_get_cell: invalid handle");

  VTermPos pos = { .row = Int_val(v_row), .col = Int_val(v_col) };
  VTermScreenCell cell;
  memset(&cell, 0, sizeof(cell));
  vterm_screen_get_cell(h->screen, pos, &cell);

  char buf[VTERM_MAX_CHARS_PER_CELL * 4 + 1];
  size_t len = 0;
  for (int k = 0; k < VTERM_MAX_CHARS_PER_CELL && cell.chars[k] != 0; k++) {
    len += utf8_encode(cell.chars[k], buf + len);
  }
  v_text = caml_alloc_initialized_string(len, buf);

  int fg_packed = -1;
  if (!VTERM_COLOR_IS_DEFAULT_FG(&cell.fg)) {
    VTermColor fg = cell.fg;
    vterm_screen_convert_color_to_rgb(h->screen, &fg);
    fg_packed = ((int)fg.rgb.red << 16) | ((int)fg.rgb.green << 8) | (int)fg.rgb.blue;
  }

  int bg_packed = -1;
  if (!VTERM_COLOR_IS_DEFAULT_BG(&cell.bg)) {
    VTermColor bg = cell.bg;
    vterm_screen_convert_color_to_rgb(h->screen, &bg);
    bg_packed = ((int)bg.rgb.red << 16) | ((int)bg.rgb.green << 8) | (int)bg.rgb.blue;
  }

  int attrs_bits = 0;
  if (cell.attrs.bold) attrs_bits |= (1 << 0);
  if (cell.attrs.italic) attrs_bits |= (1 << 1);
  if (cell.attrs.blink) attrs_bits |= (1 << 2);
  if (cell.attrs.reverse) attrs_bits |= (1 << 3);
  if (cell.attrs.strike) attrs_bits |= (1 << 4);
  attrs_bits |= ((cell.attrs.underline & 0x3) << 5);

  res = caml_alloc_tuple(5);
  Store_field(res, 0, v_text);
  Store_field(res, 1, Val_int((int)cell.width));
  Store_field(res, 2, Val_int(fg_packed));
  Store_field(res, 3, Val_int(bg_packed));
  Store_field(res, 4, Val_int(attrs_bits));
  CAMLreturn(res);
}

CAMLprim value ixtty_vterm_scrollback(value v_h, value v_max_lines) {
  CAMLparam2(v_h, v_max_lines);
  CAMLlocal2(arr, s);
  ixtty_vterm_t *h = Vterm_val(v_h);
  if (!h) caml_failwith("ixtty_vterm_scrollback: invalid handle");

  int max_lines = Int_val(v_max_lines);
  int count = h->sb_count;
  if (max_lines >= 0 && max_lines < count) {
    count = max_lines;
  }
  arr = caml_alloc(count, 0);
  int start_offset = h->sb_count - count;
  for (int i = 0; i < count; i++) {
    int idx = (h->sb_head + start_offset + i) % h->sb_cap;
    const char *line = h->sb_lines[idx] ? h->sb_lines[idx] : "";
    s = caml_copy_string(line);
    Store_field(arr, i, s);
  }
  CAMLreturn(arr);
}
