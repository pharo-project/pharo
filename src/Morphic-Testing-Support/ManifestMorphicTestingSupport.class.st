"
I hold helpers for the tests that need an open user interface.

- `AbstractUITestCase` is the superclass of these tests. It skips them when Pharo runs without user interface.
- `MenuCapturingMorph` catches a menu that opens, which would block the test.
- `KMCatcherMorph` records the shortcuts pressed.

I also hold the tests of the simulation of the mouse and the keyboard, `SimulateMouseTest` and `SimulateKeystrokesTest`. They open morphs in the world of the user.

*Used by*: `Morphic-Tests`, `Tools-Tests` and `Spec2-Morphic-Backend-Tests`.
"
Class {
	#name : 'ManifestMorphicTestingSupport',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Testing-Support-Manifest',
	#package : 'Morphic-Testing-Support',
	#tag : 'Manifest'
}
