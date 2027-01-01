"
I hold the objects that describe Pharo code in the image: classes and metaclasses, their layouts and variables, compiled methods and blocks, protocols, pragmas and packages.
They are the live objects that run the system, not a model beside it: changing them changes the image.

## Entry points

- `Class` and `CompiledMethod`, for the code itself.
- `PackageOrganizer`, with `PackageOrganizer default`, for the packages and their tags.
- `Slot` and `LiteralVariable`, for the variables. Both are subclasses of `Variable`.

## Interactions with other packages

*Depends on*:
- `Kernel` and the `Collections-*` packages of the bootstrap.
- `System-Announcements`, to announce the changes of classes, methods, protocols and packages. The tools listen to them to stay up to date.

*Used by*:
- `Shift-ClassBuilder`, which builds and modifies my classes. I only reach it through `ClassDescription>>#classInstaller`.
- `OpalCompiler-Core`, which generates my compiled methods and asks my variables to emit their own bytecode.
- `Traits`, `Reflectivity`, `Fuel-Core` and the development tools.

*Must not depend on*: `Traits` and `OpalCompiler-Core`. I am in the first image of the bootstrap, and they are loaded after me.

## Extension points

- `Slot` and `ClassVariable` are subclassed to define variables with their own way to read and write a value. `VariablesLibrary` holds examples.
"
Class {
	#name : 'ManifestKernelCodeModel',
	#superclass : 'PackageManifest',
	#category : 'Kernel-CodeModel-Manifest',
	#package : 'Kernel-CodeModel',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestKernelCodeModel class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive' #'Shift-ClassBuilder')
]
