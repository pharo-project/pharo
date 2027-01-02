"
I implement traits: sets of methods and slots that several classes can use, whatever their superclass.

## Entry points

```smalltalk
(Trait << #TGreeter
	slots: { #greeting };
	package: 'MyPackage') install
```

- `Trait` is the class of the traits.
- `TaAbstractComposition` is the root of the ways to combine traits: `+` for a sum, `-` to remove a method, `@` to give a method another name.
- `TraitedMetaclass` is the class of the metaclasses of the classes that use traits. `TraitedClass` holds the methods added to these classes.

A class gets a copy of each method of its traits. `TraitChange` updates the copies when a trait changes.

## Interactions with other packages

*Depends on*: `Shift-ClassBuilder` to build the classes, `ClassDefinitionPrinters` to print the definitions, and `ParseTreeRewriter` to rename slots and methods in the copied code. I plug into the first two with `TraitBuilderEnhancer` and `TraitClassDefinitionCustomizer`.

*Used by*: `Kernel-Traits`, which holds general traits, and any package that uses a trait.

*Must not depend on*: `Kernel-Traits` or any package loaded after me. I am loaded during the bootstrap, after the compiler.

## Design Rationale

I am not in the kernel on purpose: `Kernel` and `Kernel-CodeModel` must work without traits, so none of their classes can use one. When they need to know about traits, they offer a place where I plug in, and never name my classes.
"
Class {
	#name : 'ManifestTraits',
	#superclass : 'PackageManifest',
	#category : 'Traits-Manifest',
	#package : 'Traits',
	#tag : 'Manifest'
}
