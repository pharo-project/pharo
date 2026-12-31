"
I hold a model of Pharo code: packages, classes, traits, methods, variables and comments, as objects that do not need the code to be in the image. A tool can so browse or change the code of a repository, or of another version, without loading it.
I replace `Ring-Definitions-Core`, the old model, which is deprecated.

## Entry points

- `RGEnvironment` is a model of a whole system. Send it `ask` to search in it.
- `RGPackage`, `RGBehavior` and `RGMethod` are its main elements. `RGClass`, `RGTrait` and `RGMetaclass` are only factories: what makes a behavior a class or a trait is its strategy, a subclass of `RGBehaviorStrategy`.
- `RGEnvironmentBackend` says where the data come from. `RGReadOnlyImageBackend` reads the image when it is asked.

## Interactions with other packages

*Depends on*: `Kernel-CodeModel`, whose classes I model, and `AST-Core`.

*Used by*: `PharoBootstrap` to build an image from its sources, `Calypso-Ring` and `Calypso-SystemPlugins-Monticello-Browser` to browse code that is not loaded, and `Ring-Monticello`.
"
Class {
	#name : 'ManifestRingCore',
	#superclass : 'PackageManifest',
	#category : 'Ring-Core-Manifest',
	#package : 'Ring-Core',
	#tag : 'Manifest'
}
