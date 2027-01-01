"
I print the definition of a class or trait as the text that the tools show and that defines it again when it is evaluated.

## Entry points

```smalltalk
(ClassDefinitionPrinter for: Point) definitionString
```

`ClassDefinitionPrinter` picks the printer. There is one subclass per syntax: `FluidClassDefinitionPrinter` for the current one, `OldPharoClassDefinitionPrinter` for the one used until Pharo 9, and `LegacyClassDefinitionPrinter` for the one with categories and pools.

## Interactions with other packages

*Depends on*: only the packages of the bootstrap.

*Used by*: `Traits`, `Ring-Core`, `OpalCompiler-UI`, `Calypso-SystemTools-Core` and `Calypso-SystemPlugins-Traits-Browser`.

*Must not depend on*: `Traits`. The traits add their part of the definition through a customizer.

## Extension points

A subclass of `AbstractClassDefinitionCustomizer`, registered with `ClassDefinitionPrinter class>>#addCustomizer:`, adds its own parts to the printed definitions. `Traits` does it with `TraitClassDefinitionCustomizer`.
"
Class {
	#name : 'ManifestClassDefinitionPrinters',
	#superclass : 'PackageManifest',
	#category : 'ClassDefinitionPrinters-Manifest',
	#package : 'ClassDefinitionPrinters',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestClassDefinitionPrinters class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Collections-Streams' #'Collections-Abstract')
]
