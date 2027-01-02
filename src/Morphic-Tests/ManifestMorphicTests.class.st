"
I hold the tests of `Morphic-Core`, and tests of `Morphic-Widgets`, `Morphic-Halos`, `Morphic-Widgets-Tree`, `Morphic-Widgets-Menubar` and the native windows of `Morphic-Desktop`.
Some of them open morphs in the world of the user. `MorphicNativeWindowTest` and `MorphicWindowManagerTest` open windows of the operating system, and are skipped without user interface.
`DelaySchedulerBackgroundWorkerMorph` is not run by the tests: it checks a scheduler by hand.
"
Class {
	#name : 'ManifestMorphicTests',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Tests-Manifest',
	#package : 'Morphic-Tests',
	#tag : 'Manifest'
}
