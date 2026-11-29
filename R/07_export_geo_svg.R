# ============================================================
# Objective / 分析目标: 将审图号底图 GS(2024)0650 投影、简化并导出为 SVG 路径（网页交互地图用）
# Export simplified, projected province outlines + ten-dash line as SVG path strings.
# Output / 输出: web/geo_paths.json
# ============================================================
source("R/00_setup.R")
BM <- load_basemap()
prov <- BM$prov |> st_simplify(dTolerance = 6000, preserveTopology = TRUE)
# 视窗：主图 + 南海小图 / view boxes
xr <- c(-2.7e6, 2.95e6); yr <- c(1.80e6, 6.0e6); W <- 1000; H <- W * diff(yr) / diff(xr)
tx <- function(x) (x - xr[1]) / diff(xr) * W; ty <- function(y) (yr[2] - y) / diff(yr) * H
# 南海小图映射到右下角 / inset placement
ixr <- c(0.33e6, 1.87e6); iyr <- c(0.30e6, 2.35e6); iw <- 140; ih <- iw * diff(iyr) / diff(ixr)
ix0 <- W - iw - 4; iy0 <- H - ih - 4
itx <- function(x) ix0 + (x - ixr[1]) / diff(ixr) * iw; ity <- function(y) iy0 + (iyr[2] - y) / diff(iyr) * ih
to_path <- function(g, fx, fy) {
  polys <- st_cast(st_sfc(g), "POLYGON")
  paste(vapply(polys, function(p) {
    paste(vapply(p, function(ring) {
      xy <- ring[, 1:2, drop = FALSE]
      paste0("M", paste(sprintf("%.1f,%.1f", fx(xy[, 1]), fy(xy[, 2])), collapse = "L"), "Z")
    }, ""), collapse = "")
  }, ""), collapse = "")
}
line_path <- function(g, fx, fy) {
  ls <- st_cast(st_sfc(g), "LINESTRING")
  paste(vapply(ls, function(l) paste0("M", paste(sprintf("%.1f,%.1f", fx(l[, 1]), fy(l[, 2])), collapse = "L")), ""), collapse = "")
}
main <- setNames(lapply(seq_len(nrow(prov)), function(i) to_path(st_geometry(prov)[[i]], tx, ty)), prov$region)
# 小图仅包含海南及南海岛礁与台湾一角 / inset geometry
clip_box <- st_as_sfc(st_bbox(c(xmin = ixr[1], ymin = iyr[1], xmax = ixr[2], ymax = iyr[2]), crs = st_crs(prov)))
ins_poly <- suppressWarnings(st_intersection(prov, clip_box))
inset <- setNames(lapply(seq_len(nrow(ins_poly)), function(i) to_path(st_geometry(ins_poly)[[i]], itx, ity)), ins_poly$region)
l10 <- BM$line10 |> st_geometry() |> st_union()
out <- list(width = W, height = round(H, 1), inset_box = c(ix0, iy0, iw, round(ih, 1)),
            main = main, inset = inset, line10 = line_path(l10, itx, ity),
            note = "底图审图号 GS(2024)0650；Albers 投影；6 km 简化，仅供示意")
jsonlite::write_json(out, "web/geo_paths.json", auto_unbox = TRUE)
cat("size KB:", file.size("web/geo_paths.json") / 1024, "\n")
