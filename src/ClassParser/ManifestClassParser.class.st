"
I parse the text of a class definition and answer a tree of nodes that describes it: name, superclass, slots, traits, package and tag, each with its position in the text.
I do not create the class: this is the job of `Shift-ClassBuilder`.

## Entry points

```smalltalk
CDFluidClassDefinitionParser parse: 'Object << #MyClass slots: { #name }; package: ''MyPackage'''
```

`CDClassDefinitionNode` is the node of a class. The nodes of its parts are subclasses of `CDNode`.

## Interactions with other packages

*Depends on*: `AST-Core`, because a class definition is a Pharo expression: I convert its syntax tree into mine. `Shift-ClassBuilder`, because I add `ShiftClassBuilder>>#buildFromAST:`, which fills the builder from a parsed definition.

*Used by*: `Calypso-SystemTools-Core`, to know what the user points at in the class definition editor, and `Calypso-SystemQueries`, to find the package named in a definition.

*Must not depend on*: `UndefinedClasses`, which is loaded by the same baseline. Only its tests use me.
"
Class {
	#name : 'ManifestClassParser',
	#superclass : 'PackageManifest',
	#category : 'ClassParser-Manifest',
	#package : 'ClassParser',
	#tag : 'Manifest'
}
