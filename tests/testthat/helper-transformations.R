# test affine
# with output.dim, m is applied as it is, as EBImage::affine does
test_affine <- function(img, axes, m, output.dim = NULL){
  actual_dim <- dim(img)
  xy <- match(c("x", "y"), axes)
  ap <- c(xy, setdiff(seq_along(actual_dim), xy))
  img <- aperm(img, perm = ap)
  img <- EBImage::Image(img)
  if(is.null(output.dim)){
    adj <- .adjust_affine_matrix(actual_dim, axes, m)
    m <- adj$m
    output.dim <- adj$output.dim[xy]
  }
  img_affine <- EBImage::affine(EBImage::Image(img), m = m, output.dim = output.dim)
  img_affine <- EBImage::imageData(img_affine)
  aperm(img_affine, perm = order(ap))
}

# affine matrix of the full resolution image, in the pixel units of a
# level with scales sc (x_full = sc * x_level)
level_matrix <- function(m, sc){
  diag(c(sc, 1)) %*% m %*% diag(1 / sc)
}

# test affine
test_rotate <- function(img, axes, angle){
  actual_dim <- dim(img)
  xy <- match(c("x", "y"), axes)
  ap <- c(xy, setdiff(seq_along(actual_dim), xy))
  img <- aperm(img, perm = ap)
  img <- EBImage::Image(img)
  img_rotate <- EBImage::rotate(EBImage::Image(img), angle = angle)
  img_rotate <- EBImage::imageData(img_rotate)
  aperm(img_rotate, perm = order(ap))
}

# test scale
test_scale <- function(img, axes, output.dim){
  actual_dim <- dim(img)
  xy <- match(c("x", "y"), axes)
  ap <- c(xy, setdiff(seq_along(actual_dim), xy))
  img <- aperm(img, perm = ap)
  img <- EBImage::Image(img)
  img_scale <- EBImage::resize(EBImage::Image(img), 
                                w = output.dim[1], h = output.dim[2])
  img_scale <- EBImage::imageData(img_scale)
  aperm(img_scale, perm = order(ap))
}

# test scale
test_subset <- function(img, axes, index){
  actual_dim <- dim(img)
  xy <- match(c("x", "y"), axes)
  ap <- c(xy, setdiff(seq_along(actual_dim), xy))
  img <- aperm(img, perm = ap)
  if(length(dim(img)) == 2){
    img_subset <- img[index[[1]], index[[2]]]
  } else {
    img_subset <- img[index[[1]], index[[2]], , drop = FALSE]
  }
  aperm(img_subset, perm = order(ap))
}