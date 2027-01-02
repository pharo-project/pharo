"
I create classes and modify the existing ones: I check a definition, build the class, install it in the system, then update what depends on it, such as its subclasses, its methods and its instances.

## Entry points

- `ShiftClassInstaller` installs a class. Reach it with `Smalltalk classInstaller`, or with `classInstaller` sent to a class, and never by its name.
- `ShiftClassBuilder` holds the definition of the class to build. It is the object that the fluid syntax `Object << #MyClass` answers.
- `ShiftAnonymousClassInstaller` builds a class that is not registered in the system.

```smalltalk
Smalltalk classInstaller make: [ :builder |
	builder
		superclass: Object;
		name: #MyClass;
		slots: #( firstName lastName );
		package: 'MyPackage' ]
```

## Interactions with other packages

*Depends on*: `Kernel`, `Kernel-CodeModel` and the `Collections-*` packages of the bootstrap.

*Used by*: `Kernel-CodeModel` for every change of a class, `Traits`, `CodeImport`, `Hermes` and the refactorings. They reach me through `classInstaller`. `Traits`, `CodeImport` and the refactorings also use `ShiftClassBuilder` directly.

*Must not depend on*: `Traits`. I am in the first image of the bootstrap, and traits are loaded after me.

## Extension points

`ShDefaultBuilderEnhancer` is subclassed to add steps to the construction of some classes. The builder picks the enhancer whose class method `isApplicableFor:` answers true. `Traits` plugs in this way, with `TraitBuilderEnhancer`.
"
Class {
	#name : 'ManifestShiftClassBuilder',
	#superclass : 'PackageManifest',
	#category : 'Shift-ClassBuilder-Manifest',
	#package : 'Shift-ClassBuilder',
	#tag : 'Manifest'
}
