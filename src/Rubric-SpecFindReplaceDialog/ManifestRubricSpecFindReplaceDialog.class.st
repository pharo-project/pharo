"
I hold the find and replace dialog of the text editors of Pharo, written with Spec.
`SpRubFindReplaceService` opens it. The baseline of the IDE installs this service in the text areas of Rubric, which are in `Morphic-Widgets`.
I am a separate package so that Rubric does not depend on Spec.
"
Class {
	#name : 'ManifestRubricSpecFindReplaceDialog',
	#superclass : 'PackageManifest',
	#category : 'Rubric-SpecFindReplaceDialog-Manifest',
	#package : 'Rubric-SpecFindReplaceDialog',
	#tag : 'Manifest'
}
