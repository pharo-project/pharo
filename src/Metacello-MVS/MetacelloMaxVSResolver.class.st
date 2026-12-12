"
I resolve with maximal version selection. A version in a baseline is a lower bound within its major, as with MVS. For each project I select the latest release of that major that meets every lower bound, not the lowest.

I differ from `MetacelloMVSResolver` only in selectedVersionAmong:. The latest release of a major is the same whatever the lower bound, so a project is selected once, when first required; a later requirement either is met by it or is a missing version. Versions not selected are never read.

I do not search for a lower release when the latest one conflicts: a resolution that a lower release would satisfy can fail.
"
Class {
	#name : 'MetacelloMaxVSResolver',
	#superclass : 'MetacelloMVSResolver',
	#category : 'Metacello-MVS',
	#package : 'Metacello-MVS'
}

{ #category : 'resolving' }
MetacelloMaxVSResolver >> selectedVersionAmong: candidates [
	"The latest release of the major that meets the minimum: maximal version selection"

	^ candidates detectMax: [ :each | each ]
]
