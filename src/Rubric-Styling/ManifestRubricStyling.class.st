"
I color the code in the text editors of Rubric: `RubShoutStylerDecorator` asks `Shout` for the colors of the text each time it changes.
I am a separate package so that `Morphic-Widgets`, which holds Rubric, does not depend on `Shout`. Rubric finds my decorator by its name, `#shoutStyler`.
"
Class {
	#name : 'ManifestRubricStyling',
	#superclass : 'PackageManifest',
	#category : 'Rubric-Styling-Manifest',
	#package : 'Rubric-Styling',
	#tag : 'Manifest'
}
