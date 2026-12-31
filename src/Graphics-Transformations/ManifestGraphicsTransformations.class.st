"
I hold the transformations of 2D points between two systems of coordinates: move, scale and rotate, and the inverse of each.
`MorphicTransform` is the one that morphs use, `MatrixTransform2x3` keeps the transformation as a matrix, and `CompositeTransform` combines two of them.

*Used by*: `Morphic-Core`, for the rotated, scaled or scrolled morphs and the position of the events, and `FormCanvas-Core`, to draw through a transformation.
"
Class {
	#name : 'ManifestGraphicsTransformations',
	#superclass : 'PackageManifest',
	#category : 'Graphics-Transformations-Manifest',
	#package : 'Graphics-Transformations',
	#tag : 'Manifest'
}
