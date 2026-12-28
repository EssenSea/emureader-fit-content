/* emureader-fit-content-core.c --- Content bounds for EmuReader  -*- mode: C; -*-

Copyright (C) 2026 EssenMoon

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or (at
your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>.  */

/*
 * The module measures the content of a page independently of EmuReader's
 * renderer.  Two scopes are provided:
 *
 *   main        A port of Sioyek's Document::get_page_size_smart.  It
 *               uses a low resolution projection of non-white pixels.
 *   completion  The envelope of every visible, non-noise ink component.
 *               This includes sparse margin notes and headings which the
 *               density-based main scope deliberately ignores.
 *
 * Both scopes render the page with the same rotation that EmuReader uses
 * for the window.  The result is a normalized top-left box [x0 y0 x1 y1].
 * The module keeps the last opened document as a small, single-slot cache
 * and does not start any threads.
 */

#include "emacs-module.h"

#include <mupdf/fitz.h>

#include <math.h>
#include <stdbool.h>
#include <stdlib.h>
#include <string.h>

int plugin_is_GPL_compatible;

/* Sioyek's smart fit renders at 0.75 pixels per point.  */
#define EFC_MAIN_DPI 54.0f
/* Completion uses a somewhat higher resolution so small margin notes are
 * not lost to rounding at 54 dpi.  */
#define EFC_COMPLETION_DPI 108.0f
/* Keep pathological large-format pages from exhausting Emacs memory.  */
#define EFC_MAX_ANALYSIS_PIXELS 2000.0
#define EFC_SIOYEK_BORDER 10
#define EFC_COMPLETION_INK_THRESHOLD 16
#define EFC_COMPLETION_MIN_AREA 3
#define EFC_COMPLETION_GUARD 1
#define EFC_DOCUMENT_CACHE_SIZE 4

typedef struct
{
  char *path;
  char *file_id;
  fz_document *doc;
  int page_count;
  unsigned long age;
} EfcDocumentCache;

static EfcDocumentCache efc_cache[EFC_DOCUMENT_CACHE_SIZE];
static unsigned long efc_cache_tick;
static fz_context *efc_context;

static char *
efc_strdup (const char *s)
{
  size_t len;
  char *copy;

  if (!s)
    return NULL;
  len = strlen (s) + 1;
  copy = malloc (len);
  if (copy)
    memcpy (copy, s, len);
  return copy;
}

static void
efc_drop_cache_entry (EfcDocumentCache *entry)
{
  if (!entry)
    return;
  if (entry->doc && efc_context)
    fz_drop_document (efc_context, entry->doc);
  free (entry->path);
  free (entry->file_id);
  memset (entry, 0, sizeof *entry);
}

static bool
efc_ensure_context (void)
{
  fz_context *ctx;
  bool ok = false;

  fz_var (ok);

  if (efc_context)
    return true;

  ctx = fz_new_context (NULL, NULL, FZ_STORE_DEFAULT);
  if (!ctx)
    return false;

  fz_try (ctx)
    {
      fz_register_document_handlers (ctx);
      ok = true;
    }
  fz_catch (ctx)
    {
      ok = false;
    }

  if (!ok)
    {
      fz_drop_context (ctx);
      return false;
    }

  efc_context = ctx;
  return true;
}

static bool
efc_ensure_document (const char *path, const char *file_id,
                     EfcDocumentCache **entry_out)
{
  fz_document *doc = NULL;
  int page_count = 0;
  char *path_copy = NULL;
  char *id_copy = NULL;
  EfcDocumentCache *empty = NULL;
  EfcDocumentCache *oldest = NULL;
  EfcDocumentCache *target = NULL;
  const char *id = file_id ? file_id : "";

  fz_var (doc);
  fz_var (page_count);
  fz_var (empty);
  fz_var (oldest);
  fz_var (target);

  if (entry_out)
    *entry_out = NULL;
  if (!path || !*path)
    return false;
  if (!efc_ensure_context ())
    return false;

  for (int i = 0; i < EFC_DOCUMENT_CACHE_SIZE; ++i)
    {
      EfcDocumentCache *entry = &efc_cache[i];
      if (entry->doc && entry->path && entry->file_id
          && strcmp (entry->path, path) == 0
          && strcmp (entry->file_id, id) == 0)
        {
          entry->age = ++efc_cache_tick;
          if (entry_out)
            *entry_out = entry;
          return true;
        }
      if (!entry->doc && !empty)
        empty = entry;
      if (!oldest || entry->age < oldest->age)
        oldest = entry;
    }
  target = empty ? empty : oldest;
  if (target)
    efc_drop_cache_entry (target);

  fz_try (efc_context)
    {
      doc = fz_open_document (efc_context, path);
      page_count = fz_count_pages (efc_context, doc);
    }
  fz_catch (efc_context)
    {
      /* Keep doc so it can be dropped below if counting pages failed.  */
    }

  if (!doc || page_count <= 0)
    {
      if (doc)
        fz_drop_document (efc_context, doc);
      return false;
    }

  path_copy = efc_strdup (path);
  id_copy = efc_strdup (id);
  if (!path_copy || !id_copy)
    {
      free (path_copy);
      free (id_copy);
      fz_drop_document (efc_context, doc);
      return false;
    }

  if (!target)
    {
      free (path_copy);
      free (id_copy);
      fz_drop_document (efc_context, doc);
      return false;
    }
  target->path = path_copy;
  target->file_id = id_copy;
  target->doc = doc;
  target->page_count = page_count;
  target->age = ++efc_cache_tick;
  if (entry_out)
    *entry_out = target;
  return true;
}

/*
 * Render one page at the requested resolution and window rotation.
 * The matrix is built exactly like EmuReader's draw_page_thread so the
 * returned image coordinates match the image that EmuReader displays.
 */
static fz_pixmap *
efc_render_page (fz_context *ctx, fz_document *doc, int page_number,
                 float base_dpi, int rotation, float *used_dpi)
{
  fz_page *page = NULL;
  fz_pixmap *pix = NULL;
  float dpi = base_dpi;

  fz_var (page);
  fz_var (pix);
  fz_var (dpi);

  fz_try (ctx)
    {
      fz_rect bounds;
      double page_width, page_height, pixel_width, pixel_height;
      double largest;
      fz_matrix ctm;

      page = fz_load_page (ctx, doc, page_number);
      bounds = fz_bound_page (ctx, page);
      page_width = bounds.x1 - bounds.x0;
      page_height = bounds.y1 - bounds.y0;
      if (page_width > 0 && page_height > 0)
        {
          pixel_width = page_width * dpi / 72.0;
          pixel_height = page_height * dpi / 72.0;
          if (rotation == 90 || rotation == 270)
            {
              double tmp = pixel_width;
              pixel_width = pixel_height;
              pixel_height = tmp;
            }
          largest = pixel_width > pixel_height ? pixel_width : pixel_height;
          if (largest > EFC_MAX_ANALYSIS_PIXELS)
            dpi *= (float) (EFC_MAX_ANALYSIS_PIXELS / largest);

          ctm = fz_transform_page (bounds, dpi, (float) rotation);
          pix = fz_new_pixmap_from_page (ctx, page, ctm,
                                         fz_device_rgb (ctx), 0);
        }
    }
  fz_always (ctx)
    {
      if (page)
        fz_drop_page (ctx, page);
    }
  fz_catch (ctx)
    {
      pix = NULL;
    }

  if (pix && used_dpi)
    *used_dpi = dpi;
  return pix;
}

/*
 * Sioyek's Document::get_page_size_smart.  The post-increment loops are
 * intentional: they are part of Sioyek's historical result.
 */
static void
efc_axis_bounds (const int *histogram, int length, double total,
                 int *start_out, int *end_out)
{
  double threshold = (total / length) / 3.0;
  int start = 0;
  int end = length - 1;

  while (start < end && histogram[start++] < threshold)
    ;
  while (start < end && histogram[end--] < threshold)
    ;

  start -= EFC_SIOYEK_BORDER;
  if (start < 0)
    start = 0;
  end += EFC_SIOYEK_BORDER;
  if (end > length - 1)
    end = length - 1;

  *start_out = start;
  *end_out = end;
}

static bool
efc_main_bounds (fz_context *ctx, fz_pixmap *pix, double out[4])
{
  int width = fz_pixmap_width (ctx, pix);
  int height = fz_pixmap_height (ctx, pix);
  int components = fz_pixmap_components (ctx, pix);
  const unsigned char *samples = fz_pixmap_samples (ctx, pix);
  int *columns = NULL;
  int *rows = NULL;
  double total = 0.0;
  int x0, x1, y0, y1;
  int y, x;

  if (width <= 0 || height <= 0 || components < 3 || !samples)
    return false;

  columns = calloc ((size_t) width, sizeof *columns);
  rows = calloc ((size_t) height, sizeof *rows);
  if (!columns || !rows)
    goto fail;

  for (y = 0; y < height; ++y)
    {
      const unsigned char *line = samples + (size_t) y * width * components;
      for (x = 0; x < width; ++x)
        {
          const unsigned char *pixel = line + (size_t) x * components;
          if ((unsigned int) pixel[0] + pixel[1] + pixel[2] < 750)
            {
              ++columns[x];
              ++rows[y];
              total += 1.0;
            }
        }
    }

  efc_axis_bounds (columns, width, total, &x0, &x1);
  efc_axis_bounds (rows, height, total, &y0, &y1);

  out[0] = (double) x0 / width;
  out[1] = (double) y0 / height;
  out[2] = (double) x1 / width;
  out[3] = (double) y1 / height;
  free (columns);
  free (rows);
  return true;

 fail:
  free (columns);
  free (rows);
  return false;
}

static int
efc_compare_ints (const void *a, const void *b)
{
  int left = *(const int *) a;
  int right = *(const int *) b;

  return (left > right) - (left < right);
}

static int
efc_median (int *values, int count)
{
  qsort (values, (size_t) count, sizeof *values, efc_compare_ints);
  return values[count / 2];
}

/*
 * The completion envelope: estimate the paper/background colour, keep every
 * ink pixel that is clearly different from it, remove only tiny isolated
 * specks, and take the union of the remaining connected components.
 */
static bool
efc_completion_bounds (fz_context *ctx, fz_pixmap *pix, double out[4])
{
  int width = fz_pixmap_width (ctx, pix);
  int height = fz_pixmap_height (ctx, pix);
  int components = fz_pixmap_components (ctx, pix);
  const unsigned char *samples = fz_pixmap_samples (ctx, pix);
  size_t pixel_count;
  size_t step;
  size_t sample_columns, sample_rows, sample_count;
  int *s0 = NULL, *s1 = NULL, *s2 = NULL;
  int background[3];
  unsigned char *ink = NULL;
  int *queue = NULL;
  bool found = false;
  int min_x = width, min_y = height, max_x = -1, max_y = -1;
  int y, x;

  if (width <= 0 || height <= 0 || components < 3 || !samples)
    return false;

  pixel_count = (size_t) width * (size_t) height;
  step = (size_t) floor (sqrt ((double) pixel_count / 4096.0));
  if (step < 1)
    step = 1;
  sample_columns = ((size_t) width + step - 1) / step;
  sample_rows = ((size_t) height + step - 1) / step;
  sample_count = sample_columns * sample_rows;

  s0 = malloc (sample_count * sizeof *s0);
  s1 = malloc (sample_count * sizeof *s1);
  s2 = malloc (sample_count * sizeof *s2);
  if (!s0 || !s1 || !s2)
    goto fail;

  {
    size_t n = 0;
    size_t sy;
    for (sy = 0; sy < (size_t) height; sy += step)
      {
        size_t sx;
        const unsigned char *line
          = samples + sy * (size_t) width * components;
        for (sx = 0; sx < (size_t) width; sx += step)
          {
            const unsigned char *pixel
              = line + sx * components;
            s0[n] = pixel[0];
            s1[n] = pixel[1];
            s2[n] = pixel[2];
            ++n;
          }
      }
  }

  background[0] = efc_median (s0, (int) sample_count);
  background[1] = efc_median (s1, (int) sample_count);
  background[2] = efc_median (s2, (int) sample_count);
  free (s0);
  free (s1);
  free (s2);
  s0 = s1 = s2 = NULL;

  ink = calloc (pixel_count, sizeof *ink);
  if (!ink)
    goto fail;

  for (y = 0; y < height; ++y)
    {
      const unsigned char *line = samples + (size_t) y * width * components;
      for (x = 0; x < width; ++x)
        {
          const unsigned char *pixel = line + (size_t) x * components;
          int d0 = abs ((int) pixel[0] - background[0]);
          int d1 = abs ((int) pixel[1] - background[1]);
          int d2 = abs ((int) pixel[2] - background[2]);
          int maximum = d0 > d1 ? d0 : d1;
          if (d2 > maximum)
            maximum = d2;
          if (maximum > EFC_COMPLETION_INK_THRESHOLD)
            ink[(size_t) y * width + x] = 1;
        }
    }

  queue = malloc (pixel_count * sizeof *queue);
  if (!queue)
    goto fail;

  for (y = 0; y < height; ++y)
    {
      size_t row_start = (size_t) y * width;
      for (x = 0; x < width; ++x)
        {
          size_t start_index = row_start + (size_t) x;
          size_t head = 0, tail = 0;
          int area = 0;
          int component_min_x = x, component_max_x = x;
          int component_min_y = y, component_max_y = y;

          if (!ink[start_index])
            continue;

          ink[start_index] = 0;
          queue[tail++] = (int) start_index;

          while (head < tail)
            {
              int index = queue[head++];
              int cy = index / width;
              int cx = index % width;
              int dy;

              ++area;
              if (cx < component_min_x)
                component_min_x = cx;
              if (cx > component_max_x)
                component_max_x = cx;
              if (cy < component_min_y)
                component_min_y = cy;
              if (cy > component_max_y)
                component_max_y = cy;

              for (dy = -1; dy <= 1; ++dy)
                {
                  int dx;
                  int ny = cy + dy;
                  if (ny < 0 || ny >= height)
                    continue;
                  for (dx = -1; dx <= 1; ++dx)
                    {
                      int nx;
                      size_t neighbor;
                      if (dx == 0 && dy == 0)
                        continue;
                      nx = cx + dx;
                      if (nx < 0 || nx >= width)
                        continue;
                      neighbor = (size_t) ny * width + (size_t) nx;
                      if (ink[neighbor])
                        {
                          ink[neighbor] = 0;
                          queue[tail++] = (int) neighbor;
                        }
                    }
                }
            }

          if (area >= EFC_COMPLETION_MIN_AREA)
            {
              found = true;
              if (component_min_x < min_x)
                min_x = component_min_x;
              if (component_max_x > max_x)
                max_x = component_max_x;
              if (component_min_y < min_y)
                min_y = component_min_y;
              if (component_max_y > max_y)
                max_y = component_max_y;
            }
        }
    }

  free (ink);
  free (queue);
  ink = NULL;
  queue = NULL;

  if (!found)
    return false;

  {
    double left = (double) min_x - EFC_COMPLETION_GUARD;
    double top = (double) min_y - EFC_COMPLETION_GUARD;
    double right = (double) max_x + 1 + EFC_COMPLETION_GUARD;
    double bottom = (double) max_y + 1 + EFC_COMPLETION_GUARD;

    if (left < 0)
      left = 0;
    if (top < 0)
      top = 0;
    if (right > width)
      right = width;
    if (bottom > height)
      bottom = height;

    out[0] = left / width;
    out[1] = top / height;
    out[2] = right / width;
    out[3] = bottom / height;
  }
  return true;

 fail:
  free (s0);
  free (s1);
  free (s2);
  free (ink);
  free (queue);
  return false;
}

static double
efc_clamp_unit (double value)
{
  if (value < 0.0)
    return 0.0;
  if (value > 1.0)
    return 1.0;
  return value;
}

static void
efc_expand_bounds (double bounds[4], int width, int height,
                   float dpi, double padding_pt)
{
  double padding_x, padding_y;

  if (padding_pt < 0.0)
    padding_pt = 0.0;
  padding_x = (padding_pt * dpi / 72.0) / width;
  padding_y = (padding_pt * dpi / 72.0) / height;

  bounds[0] = efc_clamp_unit (bounds[0] - padding_x);
  bounds[1] = efc_clamp_unit (bounds[1] - padding_y);
  bounds[2] = efc_clamp_unit (bounds[2] + padding_x);
  bounds[3] = efc_clamp_unit (bounds[3] + padding_y);
}

static char *
efc_lisp_string (emacs_env *env, emacs_value value)
{
  ptrdiff_t size = 0;
  char *buffer;

  if (!env->copy_string_contents (env, value, NULL, &size))
    return NULL;
  if (size <= 0)
    return NULL;
  buffer = malloc ((size_t) size);
  if (!buffer)
    {
      env->non_local_exit_signal (env, env->intern (env, "memory-full"),
                                  env->intern (env, "nil"));
      return NULL;
    }
  if (!env->copy_string_contents (env, value, buffer, &size))
    {
      free (buffer);
      return NULL;
    }
  return buffer;
}

static emacs_value
efc_bounds (emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
  emacs_value nil = env->intern (env, "nil");
  char *path = NULL;
  char *file_id = NULL;
  ptrdiff_t page;
  ptrdiff_t rotation;
  ptrdiff_t scope;
  double padding;
  float dpi = 0.0f;
  fz_pixmap *pix = NULL;
  EfcDocumentCache *entry = NULL;
  double bounds[4];
  int width = 0;
  int height = 0;
  bool ok = false;
  emacs_value result = nil;
  int i;

  (void) nargs;
  (void) data;

  path = efc_lisp_string (env, args[0]);
  file_id = efc_lisp_string (env, args[5]);
  if (!path || !file_id)
    goto cleanup;

  page = env->extract_integer (env, args[1]);
  rotation = env->extract_integer (env, args[2]);
  scope = env->extract_integer (env, args[3]);
  padding = env->extract_float (env, args[4]);

  if (env->non_local_exit_check (env) != emacs_funcall_exit_return)
    goto cleanup;

  rotation %= 360;
  if (rotation < 0)
    rotation += 360;
  if (rotation % 90 != 0 || (scope != 0 && scope != 1))
    goto cleanup;

  if (!efc_ensure_document (path, file_id, &entry))
    goto cleanup;
  if (!entry || page < 0 || page >= entry->page_count)
    goto cleanup;

  pix = efc_render_page (efc_context, entry->doc, (int) page,
                         scope == 0 ? EFC_MAIN_DPI : EFC_COMPLETION_DPI,
                         (int) rotation, &dpi);
  if (!pix)
    goto cleanup;

  width = fz_pixmap_width (efc_context, pix);
  height = fz_pixmap_height (efc_context, pix);
  ok = scope == 0
    ? efc_main_bounds (efc_context, pix, bounds)
    : efc_completion_bounds (efc_context, pix, bounds);
  if (!ok || width <= 0 || height <= 0)
    goto cleanup;

  efc_expand_bounds (bounds, width, height, dpi, padding);

  {
    emacs_value items[4];
    for (i = 0; i < 4; ++i)
      items[i] = env->make_float (env, bounds[i]);
    result = env->funcall (env, env->intern (env, "vector"), 4, items);
  }

 cleanup:
  if (pix)
    fz_drop_pixmap (efc_context, pix);
  free (path);
  free (file_id);
  return result;
}

static void
efc_register_function (emacs_env *env, const char *name,
                       emacs_value (*function) (emacs_env *, ptrdiff_t,
                                               emacs_value *, void *),
                       ptrdiff_t min_args, ptrdiff_t max_args,
                       const char *docstring)
{
  emacs_value symbol = env->intern (env, name);
  emacs_value value
    = env->make_function (env, min_args, max_args, function,
                          docstring, NULL);
  emacs_value arguments[2] = { symbol, value };

  env->funcall (env, env->intern (env, "fset"), 2, arguments);
}

int
emacs_module_init (struct emacs_runtime *runtime)
{
  emacs_env *env = runtime->get_environment (runtime);
  emacs_value provide_args[1];

  if (!env)
    return 1;

  efc_register_function
    (env, "emureader-fit-content-dyn--bounds", efc_bounds, 6, 6,
     "Return the content box of FILE.\n\n"
     "PAGE is zero-based.  ROTATION is the window rotation in degrees\n"
     "(a multiple of 90).  SCOPE is 0 for Sioyek's main-content\n"
     "heuristic and 1 for the complete visible-content envelope.\n"
     "PADDING is extra padding in points.  FILE-ID is an opaque string\n"
     "used to invalidate the module's single-document cache.\n"
     "The result is a vector [X0 Y0 X1 Y1] of normalized ratios in the\n"
     "rotated, top-left-origin image, or nil when no content is found.");

  provide_args[0] = env->intern (env, "emureader-fit-content-dyn");
  env->funcall (env, env->intern (env, "provide"), 1, provide_args);
  return 0;
}
