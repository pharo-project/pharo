"
I am a global bound to a deprecated name of a class, typically its former name: an alias. Reading me answers the class, and signals a `VariableDeprecation` that follows the deprecation settings and PHEP-0004, as a deprecated method does.

## Examples

```
DeprecatedVariable instanceOfObject
```

## Design Rationale

- An alias is the class itself, unlike a deprecated empty subclass: `isKindOf:`, `isMemberOf:`, `==` and exception handlers keep working when code still using the old name meets instances or exceptions created by code using the new one.
- I keep the new name, not the class, and look it up at each read. An alias of a removed class stays and fails when read, as a deprecated method forwarding to a removed method does: removing a class needs no knowledge of aliases.
- Methods read me with a message (see emitValue:), not directly as other globals are, so that each read can signal my deprecation and the reading method can be rewritten to use the new name at the end of the compatibility period.
- Another global taking my name over (a class of that name being loaded) turns me back into a plain global (see value:).

## Life cycle

1. A class declares its aliases with `ClassDescription>>deprecatedAliases:in:` (or `deprecatedAliases:` without version), from its class-side initialize or from a baseline. `DeprecatedVariable class>>install:for:version:` binds me in the environment of the class.
2. Methods referring to the old name hold me as a literal and send me read.
3. I stay until the declaration is removed, at the end of my compatibility period.

## Implementation Notes

- Methods compiled before I was installed read the old binding directly: an undeclared name is fixed by `SystemEnvironment>>at:put:`, which recompiles its users; a plain global alias is replaced by me with becomeForward:, and its users are recompiled (see `DeprecatedVariable class>>replace:by:`). Finding them walks every method of the environment, 70 ms in Pharo 15, so it is done only for names already in use, not for every alias at load time.
- The value slot inherited from `LiteralVariable` is unused: my value is my new name looked up in my environment.
"
Class {
	#name : 'DeprecatedVariable',
	#superclass : 'GlobalVariable',
	#instVars : [
		'environment',
		'newName',
		'version'
	],
	#category : 'Deprecation-Variables',
	#package : 'Deprecation',
	#tag : 'Variables'
}

{ #category : 'instance creation' }
DeprecatedVariable class >> install: anOldName for: aClass version: aVersion [
	"Bind anOldName, in the environment of aClass, to a deprecated alias of aClass. Answer the alias.
	A name nobody used yet is simply added. A name used by methods compiled before (an undeclared variable, or an alias from before deprecated variables) is replaced by the alias, and those methods are recompiled to read it."

	| globals binding |
	globals := aClass environment.
	((globals includesKey: anOldName) or: [ globals undeclaredRegistry includesKey: anOldName ]) ifFalse: [
		^ globals add: (self
			   named: anOldName
			   for: aClass name
			   in: globals
			   version: aVersion) ].
	(globals includesKey: anOldName) ifFalse: [ globals at: anOldName put: aClass ].
	binding := globals associationAt: anOldName.
	(binding isKindOf: self) ifTrue: [
		^ binding
			  setNewName: aClass name environment: globals version: aVersion;
			  yourself ].
	^ self replace: binding by: (self
		   named: anOldName
		   for: aClass name
		   in: globals
		   version: aVersion)
]

{ #category : 'examples' }
DeprecatedVariable class >> instanceOfObject [
	"An alias #ObjectOfOld of Object deprecated in Pharo 14, not installed in any environment"

	<sampleInstance>
	^ self
		  named: #ObjectOfOld
		  for: #Object
		  in: Smalltalk globals
		  version: #Pharo14
]

{ #category : 'instance creation' }
DeprecatedVariable class >> named: anOldName for: aNewName in: anEnvironment version: aVersion [
	"An alias anOldName of the global aNewName of anEnvironment, deprecated in aVersion (#Pharo14), or without version when aVersion is nil, as with Object>>deprecated:"

	^ (self key: anOldName value: nil)
		  setNewName: aNewName environment: anEnvironment version: aVersion;
		  yourself
]

{ #category : 'instance creation' }
DeprecatedVariable class >> replace: aBinding by: anAlias [
	"The methods using aBinding read it directly (see GlobalVariable>>emitValue:): recompile them, so that they read anAlias through #read. This walks every method of the environment (70 ms in Pharo 15), so it is done only for names already in use."

	| users |
	users := (SystemNavigation new environment: anAlias environment) allReferencesToBinding: aBinding.
	aBinding becomeForward: anAlias.
	users do: [ :each | each recompile ].
	^ anAlias
]

{ #category : 'code generation' }
DeprecatedVariable >> emitValue: aMethodBuilder [
	"Read me with a message, not directly as other globals are, so that each read signals my deprecation"

	aMethodBuilder
		pushLiteral: self;
		send: #read
]

{ #category : 'accessing' }
DeprecatedVariable >> environment [
	"The environment where my new name is looked up"

	^ environment
]

{ #category : 'testing' }
DeprecatedVariable >> isDeprecated [

	^ true
]

{ #category : 'accessing' }
DeprecatedVariable >> newName [
	"The name of the global I am an alias of"

	^ newName
]

{ #category : 'printing' }
DeprecatedVariable >> printOn: aStream [
	"#ObjectOfOld -> #Object (deprecated in Pharo14)"

	aStream
		print: name;
		nextPutAll: ' -> ';
		print: newName;
		nextPutAll: ' (deprecated'.
	version ifNotNil: [
		aStream
			nextPutAll: ' in ';
			nextPutAll: version ].
	aStream nextPut: $)
]

{ #category : 'meta-object-protocol' }
DeprecatedVariable >> read [
	"Methods read me through this message (see emitValue:): signal my deprecation, which logs, rewrites the reading method or fails as the deprecation settings say"

	VariableDeprecation new
		variable: self;
		context: thisContext;
		explanation: 'Use ' , newName , ' instead.';
		version: version;
		rule: name -> newName;
		signal.
	^ self value
]

{ #category : 'initialization' }
DeprecatedVariable >> setNewName: aNewName environment: anEnvironment version: aVersion [

	newName := aNewName.
	environment := anEnvironment.
	version := aVersion
]

{ #category : 'accessing' }
DeprecatedVariable >> value [
	"The global my new name is bound to now. I keep no value of my own: an alias of a removed class fails when read, as a deprecated method forwarding to a removed one does"

	^ environment at: newName
]

{ #category : 'accessing' }
DeprecatedVariable >> value: anObject [
	"Another global takes my name over: a class of that name is loaded, or code stores into the name (SystemDictionary>>at:put: sends me #value: since I am the binding of the name). From then on the name is no longer an alias: it is an ordinary global holding anObject.

	Why become, although it is discouraged:
	- Every method that reads the alias holds me as a literal: its bytecode pushes me and sends #read. Putting a new binding in the dictionary would leave those methods reading me, the alias, and not the new global. The object they hold must itself turn into a GlobalVariable.
	- Pharo turns bindings into one another in place with #primitiveChangeClassTo: (an UndeclaredVariable into a GlobalVariable in SystemDictionary>>at:put:, the reverse in Class>>removeFromSystem:). That primitive needs both classes to have the same shape. I have three slots more than a GlobalVariable (environment, newName, version), so it cannot change me.
	- Moving those three slots to the properties of the variable would give me the shape of a GlobalVariable, at the cost of a property lookup on every read of an alias. We prefer to keep them as slots, and pay with this become."

	self becomeForward: (GlobalVariable key: name value: anObject)
]

{ #category : 'accessing' }
DeprecatedVariable >> version [
	"The Pharo version that deprecated me (#Pharo14), or nil when it was not given"

	^ version
]
