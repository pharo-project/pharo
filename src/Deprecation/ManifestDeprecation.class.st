"
I let a package replace a message or a class without breaking the code that uses it: the old name still works, warns its callers, and can rewrite them to use the new one.

## Entry points

A deprecated method says what to use instead, since which version, and how to rewrite its callers:

```
oldMessage
	self
		deprecated: 'Use #newMessage instead.'
		in: #Pharo15
		transformWith: '`@receiver oldMessage' -> '`@receiver newMessage'.
	^ self newMessage
```

- `deprecatedAliases:in:` keeps the former names of a class, each one bound to a `DeprecatedVariable`.
- `Deprecation` is the warning that they signal.

## Interactions with other packages

*Depends on*: `ParseTreeRewriter` to rewrite the callers, and `System-Version` to know the age of a deprecation.

*Used by*: `Deprecated15` and the other packages of deprecated code, `SUnit-Core` and `SUnit-Basic-CLI` to handle the deprecations met by the tests, and `VariablesLibrary` for its deprecated slot.

## Extension points

- A subclass of `DeprecationReaction` is a way to react to a deprecation, such as a log, a warning or an error.
- A subclass of `DeprecationRewriting` decides when the callers are rewritten.

The user chooses one of each in the settings.

## Design Rationale

I follow PHEP-0004: deprecated code works during four versions of Pharo in the kernel, and two in the other packages. The package of the deprecated method tells which period applies, so a method moved to a package such as `Deprecated15-Kernel` keeps the period of the kernel.
"
Class {
	#name : 'ManifestDeprecation',
	#superclass : 'PackageManifest',
	#category : 'Deprecation-Manifest',
	#package : 'Deprecation',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDeprecation class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'AST-Core')
]
