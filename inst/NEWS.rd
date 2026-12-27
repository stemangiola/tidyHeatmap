\name{NEWS}
\title{News for Package \pkg{tidyHeatmap}}

\section{Changes in version 1.14.0}{
	\itemize{
		\item \code{annotation_tile()} (and deprecated \code{add_tile()}) now support named color vectors for categorical (character, factor, and logical) annotations, mapping colors by value or level name instead of position (see GitHub issue #161).
	}}

\section{Changes in version 1.13.6}{
	\itemize{
		\item Fixed \code{annotation_group()} on an already grouped heatmap, and \code{cluster_row_slices} or \code{cluster_column_slices} passed to \code{heatmap()} with grouped data, failing with \code{formal argument matched by multiple actual arguments}.
	}}

\section{Changes in version 1.13.5}{
	\itemize{
		\item Fixed annotations and column groups being assigned to the wrong columns when \code{.column} is a character vector with mixed-case names (see GitHub issue #169). Without clustering, character columns may now appear in a different order, with capital letters before lowercase.
		\item Annotations and grouping columns now accept missing values in numeric, factor and logical columns. Numeric \code{NA} is drawn as missing; other missing values, and missing groups, are labelled "NA" (see GitHub issue #168).
		\item Fixed grouped heatmaps failing on R < 4.4 with \code{could not find function "\%||\%"}. The operator is now imported from rlang (see GitHub pull request #178).
		\item Fixed \code{size} being ignored by \code{annotation_bar()}, \code{annotation_point()} and \code{annotation_line()} for row annotations, where it now sets the width.
		\item \code{split_rows()} and \code{split_columns()} now support correlation distances (\code{"pearson"}, \code{"spearman"}, \code{"kendall"}) and distance functions, as already accepted by \code{ComplexHeatmap::Heatmap()}.
		\item Fixed \code{annotation_tile()} leaving factor levels without a color when the factor has more levels than the palette has colors; the palette is now interpolated, as for character columns.
	}}

\section{Changes in version 1.13.4}{
	\itemize{
		\item Removed use of \code{purrr::when()}, which is defunct in purrr 1.3.0.
	}}

\section{Changes in version 1.13.3}{
	\itemize{
		\item Fixed bug in \code{layer_symbol()} and \code{layer_text()} functions where symbols/text were incorrectly positioned in the heatmap matrix. The issue occurred when row/column names resulted in factor level ordering that didn't match the matrix ordering, causing symbols to appear in wrong cells (see GitHub issue #162). The fix uses \code{match()} to correctly align positions with the actual matrix row/column names.
		\item Replaced \code{purrr::when()} (defunct in purrr >= 1.1.0) with base \code{if}/\code{else} conditionals for compatibility with the upcoming purrr release.
	}}

\section{Changes in version 1.13.2}{
	\itemize{
		\item Removed warning about incorrect symbol positioning that could occur with certain row/column name combinations.
	}}

\section{Changes in version 1.13.0}{
	\itemize{
		\item Added color functionality to the layers of the heatmap. Now it is possible to color the layers of the heatmap by a column in the data frame.
	}}

\section{Changes in version 1.8.1}{
	\itemize{
		\item Improved custom palettes for annotations (e.g. add_tile). Now it is possible to choose a custom circlize::colorRamp2 scale.
	}}

\section{Changes in version 1.8.0}{
	\itemize{
		\item For operation from `ComplexHeatmap` that are outside the functional framework (draw functionalities), we implemented the `as_CXomplexHeatmap` function, that outputs a `ComplexHeatmap`. 
		\item We implemented the `+` operator, natively for tidyHeatmap. 
	}}

\section{Changes in version 1.7.0}{
	\itemize{
		\item the argument `.scale` is now deprecated in favour of `scale`, and it is non by default. After few requests from the user-base. This change change the meaning of old code! To help with this destructive behaviour we added a warning to inform the user. The application of such impactful change is an absolute exception, in the development of tidyHeatmap. 
	}}

