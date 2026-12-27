context('tests')

# For resetting
# testthat::snapshot_review('tests/')

test_that("basic plot",{

 
	p = 
		tidyHeatmap::heatmap(
			dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row"
		)
	
	vdiffr::expect_doppelganger("base", p)
	

})

test_that("grouped plot",{
	
	p = 
		tidyHeatmap::heatmap(
			dplyr::group_by(
				dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
				`Cell type`
				),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row"
		)
	
	
	vdiffr::expect_doppelganger("grouped", p)
	
})

test_that("annotated plot numerical continuous intereg nominal annot",{
	
	p = 
		tidyHeatmap::heatmap(
				dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row"
		) |>
		annotation_tile(CAPRA_TOTAL)
	
	vdiffr::expect_doppelganger("annotated heatmap 1", p)
	
})

test_that("annotated plot continuous annot MUST ERROR",{
	
	my_df = dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis")
	expect_error(
		tidyHeatmap::heatmap(
			 left_join(my_df,  dplyr::mutate(dplyr::distinct(my_df, sample), a = rnorm(n()))), 
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row"
		) |> 
			annotation_tile(a), "Your annotation*", fixed=FALSE) 
	
})

test_that("annotated plot continuous annot as well",{
	
	my_df = dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis")
	my_UBR = c( -0.4271163,  5.3530527, -0.7269678, -5.8277242, -4.0925786,  3.4246804, -1.6002821, -6.5576121,  -2.9980416 ,-0.6470534,  4.4336807, -0.7569798,  1.6489560)
	
	set.seed(123)
	p = 
		tidyHeatmap::heatmap(
			left_join(my_df,  dplyr::mutate(dplyr::distinct(my_df, UBR), a = my_UBR)), 
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row"
		) |>
		annotation_tile(a) |>
		annotation_tile(CAPRA_TOTAL)
	
	vdiffr::expect_doppelganger("annotated heatmap 2", p)
	
})

test_that("grouped and annotated plot",{
	
	p = 
		tidyHeatmap::heatmap(
			dplyr::group_by(
				dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
				`Cell type`
			),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row"
		) |>
		annotation_tile(CAPRA_TOTAL)
	
	
	vdiffr::expect_doppelganger("grouped annotated heatmap 1", p)
	
})

test_that("grouped double and annotated plot",{
	
	p = 
		tidyHeatmap::heatmap(
			dplyr::group_by(tidyHeatmap::pasilla,		location, type),
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted`,
			scale = "row"
		) |>
		annotation_tile(condition) |>
		annotation_tile(activation)
	
	
	vdiffr::expect_doppelganger("grouped annotated heatmap 2", p)
	
	
})

test_that("grouping error",{
	
	expect_error(
		
		tidyHeatmap::heatmap(
			dplyr::group_by(tidyHeatmap::pasilla,		location, type, condition),
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted`,
			scale = "row"
		) |>
			annotation_tile(condition) |>
			annotation_tile(activation),
		regexp = "tidyHeatmap says: At the moment just one grouping per dimension*"
	)
	
	
})

test_that("pasilla one annotation",{
	
	p = 
		tidyHeatmap::heatmap(
			tidyHeatmap::pasilla,
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted log`,
			scale = "row"
		)  |>
		annotation_tile(condition)
	
	expect_equal(class(p)[1], "InputHeatmap")
	#vdiffr::expect_doppelganger("pasilla heatmap 1", p)
	
})

test_that("pasilla 2 annotations",{
	
	p = 
		tidyHeatmap::heatmap(
			tidyHeatmap::pasilla,
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted log`,
			scale = "row"
		) |>
		annotation_tile(condition) |>
		annotation_tile(type)
	
	
	expect_equal(class(p)[1], "InputHeatmap")
	#vdiffr::expect_doppelganger("pasilla heatmap 2", p)
	
})

test_that("pasilla custom color abundance",{
	
	p = 
		tidyHeatmap::heatmap(
			tidyHeatmap::pasilla,
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted log`,
			palette_value = c("#d80000", "#ffffff", "#283cea"),
			scale = "row"
		) |>
		annotation_tile(condition) |>
		annotation_tile(type)
	
	
	expect_equal(class(p)[1], "InputHeatmap")
	#vdiffr::expect_doppelganger("custom color", p)
	
})


test_that("pasilla custom color discrete",{
	
	p = 
		tidyHeatmap::heatmap(
			tidyHeatmap::pasilla,
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted log`,
			scale = "row"
		)  |>
		annotation_tile(condition, c("#d80000", "#283cea")) |>
		annotation_tile(type)
	
	
	expect_equal(class(p)[1], "InputHeatmap")
	#vdiffr::expect_doppelganger("custom color discrete", p)
	
})

test_that("pasilla custom color contunuous",{
	
	p = 
		tidyHeatmap::heatmap(
			tidyHeatmap::pasilla,
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted log`,
			scale = "row"
		) |>
		annotation_tile(activation, c("#d80000", "#283cea"))
	
	
	expect_equal(class(p)[1], "InputHeatmap")
	#vdiffr::expect_doppelganger("custom color contunuous", p)
	
})

test_that("pasilla custom color contunuous AND discrete",{
	
	p = 
		tidyHeatmap::heatmap(
			tidyHeatmap::pasilla,
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted log`,
			scale = "row"
		) |>
		annotation_tile(condition) |>
		annotation_tile(type) |>
		annotation_tile(activation) 
	
	
	expect_equal(class(p)[1], "InputHeatmap")
	#vdiffr::expect_doppelganger("custom color both", p)
	
})

test_that("grouped and annotated plot both vertical and horizontal",{
	
	p = 
		tidyHeatmap::heatmap(
			dplyr::group_by(tidyHeatmap::pasilla,		location),
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted`,
			scale = "row"
		) |>
		annotation_tile(condition) |>
		annotation_tile(type) |>
		annotation_tile(activation) 
	
	
	vdiffr::expect_doppelganger("grouped custom color both", p)
	
})

test_that("pass arguments with ...",{
	
	p = 
		tidyHeatmap::heatmap(
			dplyr::group_by(tidyHeatmap::pasilla,		location),
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted`,
			scale = "row",
			show_heatmap_legend = FALSE
		) |>
		annotation_tile(condition) |>
		annotation_tile(type) |>
		annotation_tile(activation) 
	
	
	vdiffr::expect_doppelganger("show_heatmap_legend", p)
	
})


test_that("Custom function for fill abundance palette",{
	
	p = 
		tidyHeatmap::heatmap(
			dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row",
			palette_value = circlize::colorRamp2(c(-2, -1, 0, 1, 2), viridis::magma(5))
		)
	
	
	vdiffr::expect_doppelganger("colorRamp2", p)
	
})

test_that("Warning if data sparse",{
	
	p=
		tidyHeatmap::heatmap(
			dplyr::slice(dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"), -1),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row", 
			palette_value = circlize::colorRamp2(c(-2, -1, 0, 1, 2), viridis::magma(5))
		)
	
	vdiffr::expect_doppelganger("sparse", p)
	
})



test_that("test log of 0",{
	
	expect_error(
		tidyHeatmap::heatmap(
			dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count`,
			scale = "row", 
			transform = log	
		),
		"you applied a transformation that introduced negative infinite .value"
	)
	
	p=
			tidyHeatmap::heatmap(
			dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count`,
			scale = "row", 
			transform = log1p	
		)
	
	expect_equal(class(p)[1], "InputHeatmap")
	
})

test_that("test scale",{
	
	p=tidyHeatmap::heatmap(
				dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
				.column = UBR, 
				.row = symbol_ct, 
				.value = `read count`,
				scale = "row"
			)
	vdiffr::expect_doppelganger("scale row", p)
	
	p=tidyHeatmap::heatmap(
				dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
				.column = UBR, 
				.row = symbol_ct, 
				.value = `read count`, 
				scale = "column"
			)
	vdiffr::expect_doppelganger("scale column", p)
	
p=tidyHeatmap::heatmap(
				dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
				.column = UBR, 
				.row = symbol_ct, 
				.value = `read count`, 
				scale = "both"
			)
vdiffr::expect_doppelganger("scale both", p)

	p=tidyHeatmap::heatmap(
				dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
				.column = UBR, 
				.row = symbol_ct, 
				.value = `read count`, 
				scale = "none"
			)
	vdiffr::expect_doppelganger("scale none", p)
	
	expect_error(tidyHeatmap::heatmap(
				dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
				.column = UBR, 
				.row = symbol_ct, 
				.value = `read count`, 
				scale = "WRONG_INPUT"
			), "the scale parameter has to be one")
})

test_that("multi-type",{
	
	library(magrittr)

	p = 
		dplyr::group_by(tidyHeatmap::pasilla,		location, type) |>
		dplyr::mutate(act = activation, act2 = activation) |> 
		tidyr::nest(data = -sample) |>
		dplyr::mutate(size = c(4.014422, 3.783935, 4.844936, 4.614196, 4.138012, 3.475512, 3.739565)) |>
		dplyr::mutate(age = c(147 , 98,  96,  83, 105, 198,  73)) |>
		tidyr::unnest(data) |>
		tidyHeatmap::heatmap(
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted`, 
			transform = log1p
		) |>
		annotation_tile(condition) |>
		annotation_point(activation) |>
	  annotation_numeric(act2) |>
		annotation_tile(act) |>
		annotation_bar(size) |>
		annotation_line(age)
	
	
	vdiffr::expect_doppelganger("multi-type", p)
	
})

test_that("align-numeric",{
  
  library(magrittr)
  
  p = 
    dplyr::group_by(tidyHeatmap::pasilla,		location, type) |>
    dplyr::mutate(act = activation, act2 = activation) |> 
    tidyr::nest(data = -sample) |>
    dplyr::mutate(size = c(4.014422, 3.783935, 4.844936, 4.614196, 4.138012, 3.475512, 3.739565)) |>
    dplyr::mutate(age = c(147 , 98,  96,  83, 105, 198,  73)) |>
    tidyr::unnest(data) |>
    tidyHeatmap::heatmap(
      .column = sample,
      .row = symbol,
      .value = `count normalised adjusted`, 
      transform = log1p
    ) |>
    annotation_numeric(act2, align_to = "right") 
  
  vdiffr::expect_doppelganger("numeric-right", p)
  
})

test_that("save_pdf",{
	
	library(magrittr)
	
	filename = tempfile()
		
	tidyHeatmap::heatmap(
		dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
		.column = UBR, 
		.row = symbol_ct, 
		.value = `read count normalised log`,
		scale = "row"
	) |>
	save_pdf(filename)
	
	if (file.exists(filename)) file.remove(filename)
})

test_that("managing palette usage",{
	
	p1 = 
		tidyHeatmap::heatmap(
			tidyHeatmap::pasilla,
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted`,
			scale = "row"
		)
	
	l1 = length(p1@palette_discrete)
	lc2 = length(p1@palette_continuous)
	
	p2 = 
		tidyHeatmap::heatmap(
			dplyr::group_by(tidyHeatmap::pasilla, type),
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted`,
			scale = "row"
		)
	
	expect_equal(length(p2@palette_discrete), l1 )
	
	p3 = 
		tidyHeatmap::heatmap(
			dplyr::group_by(tidyHeatmap::pasilla,		location, type),
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted`,
			scale = "row"
		)
	
	expect_equal(length(p3@palette_discrete), length(p2@palette_discrete))
	
	p4 =
		p3 |>
		annotation_tile(condition) |>
		annotation_tile(activation)
	
	expect_equal(length(p4@palette_discrete), length(p3@palette_discrete)-1 )
	
	p5 =
		p1 |>
		annotation_tile(condition) |>
		annotation_tile(activation)
	
	expect_equal(length(p5@palette_discrete), length(p1@palette_discrete)-1 )
	expect_equal(length(p5@palette_continuous), length(p1@palette_continuous)-1 )
	
})

test_that("test sparse matrix",{
	
	p=data.frame(G = c('G1', 'G2', 'G3'), Y = c('M1', 'M1', 'M2'), V = c(1,2,3)) |>
			as_tibble() |>
			tidyHeatmap::heatmap(
				G, Y, V,
				cluster_rows = FALSE,
				cluster_columns = FALSE,
				scale = "row"
			)
	
	vdiffr::expect_doppelganger("sparse matrix", p)
	
	
})


test_that("layer symbol",{
	
	
	
	p = 
		tidyHeatmap::N52 |>
		tidyHeatmap::heatmap(
			.row = symbol_ct,
			.column = UBR,
			.value = `read count normalised log`,
			scale = "row"
		) |> 
		layer_point(
			`read count normalised log` > 4 & 
				UBR %in% c(11405, 11427)
		)
	
	
	vdiffr::expect_doppelganger("layer symbol", p)
	
	
})

test_that("split",{
	
	p = 
		tidyHeatmap::N52 |>
		tidyHeatmap::heatmap(
			.row = symbol_ct,
			.column = UBR,
			.value = `read count normalised log`,
			scale = "row"
		) |> 
		split_rows(2) |>
		split_columns(2)
	
	
	vdiffr::expect_doppelganger("split", p)
	
	
})

test_that("split_rows and split_columns accept correlation and function distances", {
  set.seed(1)
  df <- tidyr::expand_grid(gene = paste0("g", 1:8), sample = paste0("s", 1:6))
  df$value <- runif(nrow(df))
  mat <- heatmap(df, gene, sample, value)@input[[1]]
  groups <- function(d) unname(stats::cutree(stats::hclust(d), k = 3))

  for (method in c("pearson", "spearman", "kendall")) {
    hm <- heatmap(df, gene, sample, value,
      clustering_distance_rows = method, clustering_distance_columns = method
    ) |> split_rows(3) |> split_columns(3)

    expect_equal(unname(hm@input$row_split), groups(as.dist(1 - cor(t(mat), method = method))))
    expect_equal(unname(hm@input$column_split), groups(as.dist(1 - cor(mat, method = method))))
  }

  manhattan <- list(
    function(m) stats::dist(m, method = "manhattan"),
    function(x, y) sum(abs(x - y))
  )
  for (distance in manhattan) {
    hm <- heatmap(df, gene, sample, value, clustering_distance_rows = distance) |> split_rows(3)
    expect_equal(unname(hm@input$row_split), groups(stats::dist(mat, method = "manhattan")))
  }
})

test_that("legend",{
	
	p = 
		tidyHeatmap::N52 |>
		tidyHeatmap::heatmap(
			.row = symbol_ct,
			.column = UBR,
			.value = `read count normalised log`,
			scale = "row",
			show_heatmap_legend = FALSE
		) |> 
		annotation_tile(UBR, show_legend = FALSE) |>
		annotation_tile(`Cell type`, show_legend = FALSE) 
	
	vdiffr::expect_doppelganger("legend", p)
	
	
})

test_that("size annotation",{
	
	p = 
		tidyHeatmap::N52 |>
		tidyHeatmap::heatmap(
			.row = symbol_ct,
			.column = UBR,
			.value = `read count normalised log`,
			scale = "row",
			show_heatmap_legend = FALSE
		) |> 
		annotation_tile(UBR, size = unit(20, "mm")) |>
		annotation_tile(`Cell type`, size = unit(20, "mm")) 
	
	vdiffr::expect_doppelganger("size annotation", p)
	
	
})

test_that("size sets the width of row annotations and the height of column annotations", {
  df <- tidyr::expand_grid(sample = c("s1", "s2"), gene = c("g1", "g2", "g3"))
  df$value <- seq_len(nrow(df))
  df$gene_score <- as.numeric(factor(df$gene))
  df$sample_score <- as.numeric(factor(df$sample))
  hm <- heatmap(df, gene, sample, value)
  width <- function(p) grid::convertWidth(as_ComplexHeatmap(p)@left_annotation@width, "cm", valueOnly = TRUE)
  height <- function(p) grid::convertHeight(as_ComplexHeatmap(p)@top_annotation@height, "cm", valueOnly = TRUE)
  size <- grid::unit(3, "cm")

  for (f in list(annotation_bar, annotation_point, annotation_line)) {
    expect_equal(width(f(hm, gene_score, size = size)), 3)
    expect_equal(height(f(hm, sample_score, size = size)), 3)

    # Without size, the default of ComplexHeatmap applies
    expect_equal(width(f(hm, gene_score)), 1)
    expect_equal(height(f(hm, sample_score)), 1)
  }
  expect_equal(width(annotation_numeric(hm, gene_score, size = size)), 3)
})

test_that("wrap heatmap for patchwork",{
	
	library(patchwork)
	
	p = 
		tidyHeatmap::N52 |>
		tidyHeatmap::heatmap(
			.row = symbol_ct,
			.column = UBR,
			.value = `read count normalised log`,
			scale = "row"
		) %>% 
		wrap_heatmap()
	
	vdiffr::expect_doppelganger("wrap heatmap", p + p)
	
	
})

test_that("plus operator",{
	
	p = 
		tidyHeatmap::heatmap(
			dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row"
		)
	
	p = ( p+p ) |> expect_warning("Heatmap/annotation names are duplicated")
	
	
	vdiffr::expect_doppelganger("plus operator", p)
	
})

test_that("tile colorRamp2 palette",{
	
	p = 
		tidyHeatmap::heatmap(
			dplyr::filter(tidyHeatmap::N52, Category == "Angiogenesis"),
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`,
			scale = "row"
		) %>%
		annotation_tile(
			inflection,
			palette = colorRamp2(c(0, 3,10), c("white", "green", "red"))
		)
	
	
	vdiffr::expect_doppelganger("tile colorRamp2 palette", p)
	
})

test_that("annotation tile factor colour order",{
  
  # If factor levels correctly interpreted, colour palette should read in order: 
  # "first_level", "second_level", "third_level", "fourth_level"

  p = 
    tidyHeatmap::pasilla |> 
    distinct(sample) |>
    mutate(group = rep(c("first_level", "third_level", "second_level", "fourth_level"), length.out = n())) |>
    mutate(group = factor(group, levels = c("first_level", "second_level", "third_level", "fourth_level"))) |>
    right_join(tidyHeatmap::pasilla, by = "sample") |>
    tidyHeatmap::heatmap(
      .column = sample,
      .row = symbol,
      .value = `count normalised adjusted log`,
      scale = "row"
    )  |>
    annotation_tile(group, c("#FF004B", "#FF00FF", "#9700FF", "#2000FF"))
  
  vdiffr::expect_doppelganger("tile factor custom palette", p)
  
})


test_that("every level of a factor annotation gets a color when the palette is shorter", {
  df <- tidyr::expand_grid(sample = c("s1", "s2"), gene = sprintf("g%02d", 1:12))
  df$value <- seq_len(nrow(df))
  df$gene_character <- df$gene
  df$gene_factor <- factor(df$gene)
  hm <- heatmap(df, gene, sample, value)
  colors <- function(p) p@left_annotation$color[[1]]

  # The default palette has 9 colors
  default <- colors(annotation_tile(hm, gene_factor))
  expect_equal(default, colors(annotation_tile(hm, gene_character)))
  expect_length(unique(default), 12)

  custom <- colors(annotation_tile(hm, gene_factor, palette = c("#000000", "#FFFFFF")))
  expect_named(custom, levels(df$gene_factor))
  expect_length(unique(custom), 12)
  expect_equal(unname(custom[c(1, 12)]), c("#000000", "#FFFFFF"))

  # Unused levels do not change the colors of the levels in use
  df$gene_unused <- factor(rep(c("a", "b"), 12), levels = c("a", "b", "c"))
  hm <- heatmap(df, gene, sample, value)
  unused <- colors(annotation_tile(hm, gene_unused, palette = c("#000000", "#FFFFFF")))
  expect_equal(unused[c("a", "b")], c(a = "#000000", b = "#FFFFFF"))
})

test_that("named color vectors map categorical tile annotations by name (issue #161)", {
  df <- tibble::tibble(
    row = rep(c("g1", "g2"), each = 3),
    col = rep(c("s1", "s2", "s3"), times = 2),
    val = c(1, 2, 3, 4, 5, 6),
    cat = rep(c("alpha", "beta", "gamma"), times = 2),
    cat_f = factor(rep(c("alpha", "beta", "gamma"), times = 2), levels = c("gamma", "alpha", "beta")),
    flag = rep(c(TRUE, FALSE, TRUE), times = 2)
  )
  pal <- c(gamma = "#0000FF", alpha = "#FF0000", beta = "#00FF00")
  hm <- heatmap(df, row, col, val)

  # Character column via annotation_tile() and deprecated add_tile()
  hm_char <- annotation_tile(hm, cat, palette = pal)
  expect_equal(
    hm_char@top_annotation$color[[1]][c("alpha", "beta", "gamma")],
    c(alpha = "#FF0000", beta = "#00FF00", gamma = "#0000FF")
  )
  ch_char <- as_ComplexHeatmap(hm_char)
  cm_char <- ch_char@top_annotation@anno_list$cat@color_mapping
  expect_equal(
    grDevices::col2rgb(ComplexHeatmap::map_to_colors(cm_char, c("alpha", "beta", "gamma"))),
    grDevices::col2rgb(c("#FF0000", "#00FF00", "#0000FF"))
  )

  expect_warning(
    hm_add_tile <- add_tile(hm, cat, palette = pal),
    "deprecated"
  )
  expect_equal(
    hm_add_tile@top_annotation$color[[1]][c("alpha", "beta", "gamma")],
    c(alpha = "#FF0000", beta = "#00FF00", gamma = "#0000FF")
  )

  # Factor column preserves factor level order while matching names
  hm_fac <- annotation_tile(hm, cat_f, palette = pal)
  expect_equal(
    hm_fac@top_annotation$color[[1]],
    c(gamma = "#0000FF", alpha = "#FF0000", beta = "#00FF00")
  )

  # Factor with unused level: omitted unused level succeeds; supplied unused level stays in level order
  df_unused <- dplyr::mutate(
    df,
    cat_unused = factor(rep(c("alpha", "beta", "alpha"), times = 2), levels = c("alpha", "beta", "unused"))
  )
  hm_unused <- heatmap(df_unused, row, col, val)
  expect_equal(
    annotation_tile(hm_unused, cat_unused, palette = c(beta = "#00FF00", alpha = "#FF0000"))@top_annotation$color[[1]],
    c(alpha = "#FF0000", beta = "#00FF00")
  )
  expect_equal(
    annotation_tile(hm_unused, cat_unused, palette = c(unused = "#111111", beta = "#00FF00", alpha = "#FF0000", extra = "#999999"))@top_annotation$color[[1]],
    c(alpha = "#FF0000", beta = "#00FF00", unused = "#111111")
  )

  # Logical column
  hm_log <- annotation_tile(hm, flag, palette = c("FALSE" = "#0000FF", "TRUE" = "#FF0000"))
  expect_equal(
    hm_log@top_annotation$color[[1]][c("TRUE", "FALSE")],
    c("TRUE" = "#FF0000", "FALSE" = "#0000FF")
  )

  # Superset palette reused across subsets assigns identical colors (row annotation as well)
  shared_pal <- c(delta = "#FFFF00", gamma = "#0000FF", alpha = "#FF0000", beta = "#00FF00")
  df_sub <- dplyr::filter(df, cat %in% c("alpha", "gamma"))
  hm_sub <- heatmap(df_sub, row, col, val) |> annotation_tile(cat, palette = shared_pal)
  expect_equal(
    hm_sub@top_annotation$color[[1]][c("alpha", "gamma")],
    c(alpha = "#FF0000", gamma = "#0000FF")
  )

  df_row <- tibble::tibble(
    row = rep(c("g1", "g2", "g3"), each = 2),
    col = rep(c("s1", "s2"), times = 3),
    val = 1:6,
    rcat = rep(c("gamma", "alpha", "beta"), each = 2)
  )
  hm_row <- heatmap(df_row, row, col, val) |> annotation_tile(rcat, palette = shared_pal)
  expect_equal(
    hm_row@left_annotation$color[[1]][c("alpha", "beta", "gamma")],
    c(alpha = "#FF0000", beta = "#00FF00", gamma = "#0000FF")
  )

  # NA annotation values are matched by "NA" after label_na()
  df_na <- dplyr::mutate(df, cat = rep(c("alpha", NA, "gamma"), times = 2))
  expect_warning(
    hm_na <- heatmap(df_na, row, col, val) |>
      annotation_tile(cat, palette = c(gamma = "#0000FF", "NA" = "#888888", alpha = "#FF0000")),
    "NA/NaN values in your annotation data"
  )
  expect_equal(
    hm_na@top_annotation$color[[1]][c("alpha", "NA", "gamma")],
    c(alpha = "#FF0000", "NA" = "#888888", gamma = "#0000FF")
  )

  # Validation errors
  expect_error(
    annotation_tile(hm, cat, palette = c(alpha = "#FF0000", beta = "#00FF00")),
    "missing colors for: gamma"
  )
  expect_error(
    annotation_tile(hm, cat, palette = c(alpha = "#FF0000", "#00FF00", "#0000FF")),
    "provide a name for every color"
  )
  expect_error(
    annotation_tile(hm, cat, palette = stats::setNames(c("#FF0000", "#00FF00", "#0000FF"), c("alpha", "beta", NA))),
    "provide a name for every color"
  )
  expect_error(
    annotation_tile(hm, cat, palette = c(alpha = "#FF0000", alpha = "#00FF00", gamma = "#0000FF")),
    "duplicate names"
  )
})


test_that("patchwork padding",{
	
	p = 
		tidyHeatmap::N52 |> 
		dplyr::filter(, Category == "Angiogenesis") |> 
		tidyHeatmap::heatmap(
			.column = UBR, 
			.row = symbol_ct, 
			.value = `read count normalised log`
		) |> 
		wrap_heatmap(padding = grid::unit(c(-10, -10, -10, -10), unit="pt"))
	
	
	vdiffr::expect_doppelganger("patchwork padding", p)
	
})

test_that("text",{
	
	base_heatmap = 
		tidyHeatmap::pasilla |>
		mutate(my_size = 5) |>
		mutate(my_text = "a") |> 
		filter(symbol %in% head(unique(tidyHeatmap::pasilla$symbol), n = 10)) |> 
		heatmap(
			.column = sample,
			.row = symbol,
			.value = `count normalised adjusted`,
			scale = "row"
		) 
	
	# Base plot
	vdiffr::expect_doppelganger(
		"text base",
		base_heatmap |> 
			layer_text(.value="gg")
	)
	
	# Text column
	vdiffr::expect_doppelganger(
		"text with text column",
		base_heatmap |> 
			layer_text(.value=my_text)
	)
	
	# Size
	vdiffr::expect_doppelganger(
		"text with size",
		base_heatmap |> 
			layer_text(.value="gg", .size = 5)
	)
	
	# Size column
	vdiffr::expect_doppelganger(
		"text with size column",
		base_heatmap |> 
			layer_text(.value="gg", .size = my_size)
	)
	
	# Two texts
	vdiffr::expect_doppelganger(
		"text multiple",
		base_heatmap |> 
			layer_text( `count normalised adjusted log` > 6 & sample == "untreated3" , .value="gg") |> 
			layer_text( `count normalised adjusted log` < 6 & sample == "untreated3" , .value="ll") 
	)
	
	# Complex
	vdiffr::expect_doppelganger(
		"text complex",
		base_heatmap |> 
			layer_text( `count normalised adjusted log` > 6 & sample == "untreated3" , .value="ll", .size = 10) |> 
			layer_text( `count normalised adjusted log` < 6 & sample == "untreated3" , .value=my_text, .size = my_size) 
	)
})


test_that("group ordering",{
  
  library(dplyr)
  
  # from https://github.com/stemangiola/tidyHeatmap/issues/127
  ds = data.frame(id = c("12.10-r1", "12.10-r2", "12.10_17w-r1", "12.10_17w-r2"),
                  set = c("x", "x", "x", "x"),
                  value = c(1, 2, 3, 4),
                  group = c("g1", "g1", "g2", "g2"))
  p = 
    as_tibble(ds) |> 
    group_by(group) |> 
    heatmap(id, set, value)
  
  
  vdiffr::expect_doppelganger("group ordering", p)
  
  # from https://github.com/stemangiola/tidyHeatmap/issues/116
  example <- tribble(~Compound_Name, ~Compound_Class, ~col, ~log2fc,
                     "L-homoserineAA", "AA", 1, 2.93,
                     "cellobioseCH", "CH", 1, 2.09,
                     "D-maltoseCH", "CH", 1, 3.08,
                     "pectinCH", "CH", 1, -3.04,
                     "raffinoseCH", "CH", 1, -2.10)
  
  p = 
    example %>%
    group_by(Compound_Class) %>%
    heatmap(.row = Compound_Name, .col = col, .value = log2fc)
  
  vdiffr::expect_doppelganger("group ordering 2", p)
  
  
})

test_that("annotation ordering",{
  
  library(dplyr)
  library(tibble)
  
  iris_long <- tribble(
    ~Species,    ~id, ~name_id,       ~measure,      ~value,
    "setosa",     47, "47_setosa",     "Sepal.Length", 5.1,
    "setosa",     47, "47_setosa",     "Sepal.Width",  3.8,
    "setosa",     47, "47_setosa",     "Petal.Length", 1.6,
    "setosa",     47, "47_setosa",     "Petal.Width",  0.2,
    "virginica", 110, "110_virginica", "Sepal.Length", 7.2,
    "virginica", 110, "110_virginica", "Sepal.Width",  3.6,
    "virginica", 110, "110_virginica", "Petal.Length", 6.1,
    "virginica", 110, "110_virginica", "Petal.Width",  2.5,
    "setosa",     13, "13_setosa",     "Sepal.Length", 4.8,
    "setosa",     13, "13_setosa",     "Sepal.Width",  3.0,
    "setosa",     13, "13_setosa",     "Petal.Length", 1.4,
    "setosa",     13, "13_setosa",     "Petal.Width",  0.1,
    "virginica", 139, "139_virginica", "Sepal.Length", 6.0,
    "virginica", 139, "139_virginica", "Sepal.Width",  3.0,
    "virginica", 139, "139_virginica", "Petal.Length", 4.8,
    "virginica", 139, "139_virginica", "Petal.Width",  1.8,
    "setosa",     28, "28_setosa",     "Sepal.Length", 5.2,
    "setosa",     28, "28_setosa",     "Sepal.Width",  3.5,
    "setosa",     28, "28_setosa",     "Petal.Length", 1.5,
    "setosa",     28, "28_setosa",     "Petal.Width",  0.2,
    "setosa",      6, "6_setosa",      "Sepal.Length", 5.4,
    "setosa",      6, "6_setosa",      "Sepal.Width",  3.9,
    "setosa",      6, "6_setosa",      "Petal.Length", 1.7,
    "setosa",      6, "6_setosa",      "Petal.Width",  0.4,
    "virginica", 123, "123_virginica", "Sepal.Length", 7.7,
    "virginica", 123, "123_virginica", "Sepal.Width",  2.8,
    "virginica", 123, "123_virginica", "Petal.Length", 6.7,
    "virginica", 123, "123_virginica", "Petal.Width",  2.0,
    "versicolor", 70, "70_versicolor", "Sepal.Length", 5.6,
    "versicolor", 70, "70_versicolor", "Sepal.Width",  2.5,
    "versicolor", 70, "70_versicolor", "Petal.Length", 3.9,
    "versicolor", 70, "70_versicolor", "Petal.Width",  1.1,
    "virginica", 102, "102_virginica", "Sepal.Length", 5.8,
    "virginica", 102, "102_virginica", "Sepal.Width",  2.7,
    "virginica", 102, "102_virginica", "Petal.Length", 5.1,
    "virginica", 102, "102_virginica", "Petal.Width",  1.9,
    "versicolor", 54, "54_versicolor", "Sepal.Length", 5.5,
    "versicolor", 54, "54_versicolor", "Sepal.Width",  2.3,
    "versicolor", 54, "54_versicolor", "Petal.Length", 4.0,
    "versicolor", 54, "54_versicolor", "Petal.Width",  1.3
  )
  
  p = iris_long %>%
    heatmap(name_id, measure, value) %>%
    annotation_tile(Species)
  
  vdiffr::expect_doppelganger("annotation ordering", p)
  

  
})

test_that("annotation_tile and grouping match matrix order for character columns (issue #169)", {
  library(dplyr)
  library(tidyr)

  # The bug only shows in locales that do not sort capital letters first,
  # so do not rely on the locale the tests are run in
  old_collate <- Sys.getlocale("LC_COLLATE")
  on.exit(Sys.setlocale("LC_COLLATE", old_collate), add = TRUE)
  suppressWarnings(Sys.setlocale("LC_COLLATE", "en_US.UTF-8"))

  protein_names <- c(
    "BTLA17plex",
    "BetaHCG24plex",
    "IL247plex",
    "IL2247plex",
    "SCF24plex",
    "sCD40L47plex"
  )

  plex_data <- tidyr::expand_grid(
    sample = paste0("S", 1:3),
    protein = protein_names
  ) |>
    mutate(
      value = row_number() / 10,
      protein_label = paste0("lbl_", protein),
      protein_group = if_else(protein %in% c("BTLA17plex", "SCF24plex"), "G1", "G2")
    )

  # Character column with tile annotation and column grouping
  hm_char <- plex_data |>
    group_by(protein_group) |>
    tidyHeatmap::heatmap(
      .row = sample,
      .column = protein,
      .value = value,
      scale = "none"
    ) |>
    annotation_tile(protein_label)

  mat_cols_char <- colnames(hm_char@input[[1]])
  expected_labels_char <- paste0("lbl_", mat_cols_char)
  expected_groups_char <- if_else(mat_cols_char %in% c("BTLA17plex", "SCF24plex"), "G1", "G2")

  expect_equal(hm_char@top_annotation$annot[[1]], expected_labels_char)
  expect_equal(hm_char@input$column_split, expected_groups_char)
  expect_silent(as_ComplexHeatmap(hm_char))

  # Factor column with custom levels
  plex_factor <- plex_data |>
    mutate(protein = factor(protein, levels = rev(protein_names)))

  hm_fac <- plex_factor |>
    tidyHeatmap::heatmap(
      .row = sample,
      .column = protein,
      .value = value,
      scale = "none"
    ) |>
    annotation_tile(protein_label)

  mat_cols_fac <- colnames(hm_fac@input[[1]])
  expect_equal(mat_cols_fac, rev(protein_names))
  expect_equal(hm_fac@top_annotation$annot[[1]], paste0("lbl_", mat_cols_fac))

  # Sparse matrix with character column
  hm_sparse <- plex_data |>
    filter(!(sample == "S1" & protein == "BTLA17plex")) |>
    tidyHeatmap::heatmap(
      .row = sample,
      .column = protein,
      .value = value,
      scale = "none"
    ) |>
    annotation_tile(protein_label)

  expect_equal(
    hm_sparse@top_annotation$annot[[1]],
    paste0("lbl_", colnames(hm_sparse@input[[1]]))
  )

  # Drawn example from issue #169. Clustering is off because the samples are
  # evenly spaced, so tied dendrograms could change the plot between systems
  p <- plex_data |>
    mutate(protein_label = protein) |>
    tidyHeatmap::heatmap(
      .row = sample,
      .column = protein,
      .value = value,
      scale = "none",
      cluster_rows = FALSE,
      cluster_columns = FALSE
    ) |>
    annotation_tile(protein_label)

  vdiffr::expect_doppelganger("annotation tile character column issue 169", p)
})

test_that("annotation_group passes aesthetics and works with grouping columns", {
  library(tidyHeatmap)
  library(dplyr)
  library(grid)
  df <- tidyHeatmap::N52

  p0 <- df |>
    group_by(CAPRA_TOTAL) |> 
    tidyHeatmap::heatmap(
      .column = UBR,
      .row = symbol_ct,
      .value = `read count normalised log`,
      scale = "row",
      cluster_rows = FALSE,
      cluster_columns = FALSE
    ) 
  
  # Test with default aesthetics
  p1 <- df |>
    tidyHeatmap::heatmap(
      .column = UBR,
      .row = symbol_ct,
      .value = `read count normalised log`,
      scale = "row",
      cluster_rows = FALSE,
      cluster_columns = FALSE
    ) |> 
    annotation_group(CAPRA_TOTAL)

  vdiffr::expect_doppelganger("plot_annotation_group_groupby", p0)
  vdiffr::expect_doppelganger("plot_annotation_group", p1)
  
  expect_s4_class(p1, "InputHeatmap")
  expect_equal(p1@arguments$group_label_fontsize, 8)
  expect_true(p1@arguments$show_group_name)
  expect_equal(p1@arguments$group_strip_height, unit(9, "pt"))
  expect_silent(as_ComplexHeatmap(p1))

  # Test with custom aesthetics
  p2 <- df |>
    tidyHeatmap::heatmap(
      .column = UBR,
      .row = symbol_ct,
      .value = `read count normalised log`,
      scale = "row",
      cluster_rows = FALSE,
      cluster_columns = FALSE
    ) |> 
    annotation_group(
      CAPRA_TOTAL,
      palette_grouping = list(c("#FF0000", "#00FF00", "#0000FF")),
      group_label_fontsize = 20,
      show_group_name = FALSE,
      group_strip_height = unit(50, "pt")
    )

  expect_s4_class(p2, "InputHeatmap")
  expect_equal(p2@arguments$palette_grouping[[1]], c("#FF0000", "#00FF00", "#0000FF"))
  expect_equal(p2@arguments$group_label_fontsize, 20)
  expect_false(p2@arguments$show_group_name)
  expect_equal(p2@arguments$group_strip_height, unit(50, "pt"))
  expect_silent(as_ComplexHeatmap(p2))

  # Test with renamed grouping column
  df2 <- df |> rename(a = CAPRA_TOTAL)
  p3 <- df2 |>
    tidyHeatmap::heatmap(
      .column = UBR,
      .row = symbol_ct,
      .value = `read count normalised log`,
      scale = "row",
      cluster_rows = FALSE,
      cluster_columns = FALSE
    ) |> 
    annotation_group(a)
  expect_s4_class(p3, "InputHeatmap")
  expect_silent(as_ComplexHeatmap(p3))

  # Test with row grouping (Cell type)
  p4 <- df |>
    tidyHeatmap::heatmap(
      .column = UBR,
      .row = symbol_ct,
      .value = `read count normalised log`,
      scale = "row",
      cluster_rows = FALSE,
      cluster_columns = FALSE
    ) |> 
    annotation_group(`Cell type`,
      palette_grouping = list(c("#FF0000", "#00FF00", "#0000FF", "#FFA500")),
      group_label_fontsize = 14,
      show_group_name = TRUE,
      group_strip_height = unit(30, "pt")
    )
  expect_s4_class(p4, "InputHeatmap")
  expect_equal(p4@arguments$group_label_fontsize, 14)
  expect_true(p4@arguments$show_group_name)
  expect_equal(p4@arguments$group_strip_height, unit(30, "pt"))
  expect_silent(as_ComplexHeatmap(p4))
})

test_that("NA/NaN handling in annotations", {
  # Create test data with NA/NaN values in annotations
  test_data <- data.frame(
    sample = c("s1", "s2", "s3"),
    gene = c("g1", "g1", "g1"),
    value = c(1.5, 2.1, 1.8),
    status = c("active", NA, "inactive"),
    stringsAsFactors = FALSE
  ) %>% as_tibble()
  
  # Test that NA/NaN values are handled gracefully with warning
  expect_warning(
    p <- test_data %>%
      heatmap(sample, gene, value) %>%
      annotation_tile(status),
    "tidyHeatmap says: You have NA/NaN values in your annotation data. These will be replaced with 'NA'."
  )
  
  # Verify the heatmap is created successfully
  expect_s4_class(p, "InputHeatmap")
})



# not sure why I need the as_tibble here

test_that("grouping arguments that are already set do not fail", {
  grouped <- tidyHeatmap::N52 |>
    dplyr::group_by(CAPRA_TOTAL) |>
    tidyHeatmap::heatmap(symbol_ct, UBR, `read count normalised log`)

  again <- grouped |> annotation_group(CAPRA_TOTAL)
  expect_s4_class(as_ComplexHeatmap(again), "Heatmap")
  expect_false(again@input$cluster_column_slices)

  # A value given to heatmap() is kept
  own <- tidyHeatmap::N52 |>
    dplyr::group_by(CAPRA_TOTAL) |>
    tidyHeatmap::heatmap(symbol_ct, UBR, `read count normalised log`, cluster_column_slices = TRUE)
  expect_true(own@input$cluster_column_slices)
  expect_s4_class(as_ComplexHeatmap(own), "Heatmap")
})
