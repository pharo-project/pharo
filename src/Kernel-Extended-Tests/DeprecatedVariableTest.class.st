"
I test `DeprecatedVariable` and `VariableDeprecation`: aliases declared with `ClassDescription>>deprecatedAliases:in:` in an environment of my own, read by methods compiled there, under the deprecation settings.
"
Class {
	#name : 'DeprecatedVariableTest',
	#superclass : 'TestCase',
	#instVars : [
		'classFactory',
		'renamed',
		'reader'
	],
	#category : 'Kernel-Extended-Tests-Deprecation',
	#package : 'Kernel-Extended-Tests',
	#tag : 'Deprecation'
}

{ #category : 'helpers' }
DeprecatedVariableTest >> compileReaderOf: aName [
	"A method of reader answering the global aName, which may be undeclared yet, as when code is loaded before the name it uses"

	reader compiler
		permitUndeclared: true;
		install: 'readAlias ^ ' , aName
]

{ #category : 'helpers' }
DeprecatedVariableTest >> deprecationsWhileReading [
	"The text of each deprecation signaled by reading the alias, each resumed without its default action"

	| texts |
	texts := OrderedCollection new.
	[ reader new perform: #readAlias ]
		on: VariableDeprecation
		do: [ :each |
			texts add: each messageText.
			each resume ].
	^ texts
]

{ #category : 'helpers' }
DeprecatedVariableTest >> globals [

	^ classFactory environment
]

{ #category : 'helpers' }
DeprecatedVariableTest >> readWithRewriting: aRewriting [
	"Read the alias with aRewriting, running the default action of its deprecation as if nobody handled it: on the Pharo CI, SUnit makes a deprecation reaching it an error"

	| oldReaction oldRewriting |
	oldReaction := Deprecation reaction.
	oldRewriting := Deprecation rewriting.
	Deprecation
		reaction: IgnoreDeprecationReaction;
		rewriting: aRewriting.
	^ [
		  [ reader new perform: #readAlias ]
			  on: VariableDeprecation
			  do: [ :each | each resume: each defaultAction ] ] ensure: [
			  Deprecation
				  reaction: oldReaction;
				  rewriting: oldRewriting ]
]

{ #category : 'helpers' }
DeprecatedVariableTest >> readerSource [

	^ (reader >> #readAlias) sourceCode
]

{ #category : 'running' }
DeprecatedVariableTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: SystemEnvironment new.
	renamed := classFactory newClass.
	reader := classFactory newClass
]

{ #category : 'helpers' }
DeprecatedVariableTest >> subclassOfAnAlias [
	"A subclass of renamed whose definition names it by the alias OldName, as Monticello or a class definition gives it to the class builder"

	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	^ classFactory make: [ :builder |
		  builder
			  superclass: renamed;
			  superclassBinding: (self globals associationAt: #OldName) ]
]

{ #category : 'running' }
DeprecatedVariableTest >> tearDown [

	classFactory cleanUp.
	super tearDown
]

{ #category : 'tests' }
DeprecatedVariableTest >> testAMethodCompiledAgainstAnAliasOfBeforeReadsIt [
	"Before deprecated variables, an alias was a plain global, which methods read directly"

	self globals at: #OldName put: renamed.
	self compileReaderOf: 'OldName'.
	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	self assert: (self globals associationAt: #OldName) isDeprecated.
	self assert: self deprecationsWhileReading size equals: 1
]

{ #category : 'tests' }
DeprecatedVariableTest >> testAMethodCompiledBeforeTheAliasReadsIt [
	"The method was compiled while the name was undeclared"

	self compileReaderOf: 'OldName'.
	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	self assert: self deprecationsWhileReading size equals: 1
]

{ #category : 'tests' }
DeprecatedVariableTest >> testAnAliasAtTheEndOfItsPeriodRewritesTheReader [

	renamed deprecatedAliases: #( #OldName ) in: #Pharo1.
	self compileReaderOf: 'OldName'.
	self assert: (self readWithRewriting: CompatibilityPeriodRewriteDeprecation) identicalTo: renamed.
	self assert: (self readerSource includesSubstring: renamed name).
	self deny: (self readerSource includesSubstring: 'OldName')
]

{ #category : 'tests' }
DeprecatedVariableTest >> testAnAliasInItsPeriodDoesNotRewriteTheReader [

	renamed deprecatedAliases: #( #OldName ) in: 'Pharo' , SystemVersion current major printString.
	self compileReaderOf: 'OldName'.
	self readWithRewriting: CompatibilityPeriodRewriteDeprecation.
	self assert: (self readerSource includesSubstring: 'OldName')
]

{ #category : 'tests' }
DeprecatedVariableTest >> testAnAliasIsTheClass [

	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	self assert: (self globals at: #OldName) identicalTo: renamed.
	self assert: (self globals associationAt: #OldName) isDeprecated.
	self deny: (self globals associationAt: renamed name) isDeprecated
]

{ #category : 'tests' }
DeprecatedVariableTest >> testAnAliasOfARemovedClassFailsWhenRead [
	"As a deprecated method forwarding to a removed method"

	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	classFactory delete: renamed.
	self should: [ (self globals associationAt: #OldName) value ] raise: KeyNotFound
]

{ #category : 'tests' }
DeprecatedVariableTest >> testAnAliasWithoutVersionDoesNotRewriteTheReader [

	renamed deprecatedAliases: #( #OldName ).
	self compileReaderOf: 'OldName'.
	self readWithRewriting: CompatibilityPeriodRewriteDeprecation.
	self assert: (self readerSource includesSubstring: 'OldName')
]

{ #category : 'tests' }
DeprecatedVariableTest >> testAnotherGlobalTakesTheNameOver [

	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	self globals at: #OldName put: 42.
	self assert: (self globals at: #OldName) equals: 42.
	self deny: (self globals associationAt: #OldName) isDeprecated
]

{ #category : 'tests' }
DeprecatedVariableTest >> testChangedSubclassGivenOnlyItsSuperclassForgetsTheAlias [
	"As in testSubclassOfAnAliasGivenOnlyItsSuperclassForgetsTheAlias, but the definition also changes the class, which is replaced"

	| subclass |
	subclass := self subclassOfAnAlias.
	subclass := classFactory make: [ :builder |
		            builder
			            name: subclass name;
			            superclass: renamed;
			            slots: #( added ) ].

	self assert: subclass superclassNameForDefinition equals: renamed name
]

{ #category : 'tests' }
DeprecatedVariableTest >> testChangingTheSuperclassOfASubclassOfAnAliasForgetsTheAlias [
	"Redefining the subclass with another superclass drops the alias: the class never keeps the binding of a class that is not its superclass"

	| subclass |
	subclass := self class classInstaller
		            update: self subclassOfAnAlias
		            to: [ :builder | builder superclass: Object ].

	self assert: subclass superclassNameForDefinition equals: #Object
]

{ #category : 'tests' }
DeprecatedVariableTest >> testDeclaringAnAliasAgainKeepsOneAlias [

	| alias |
	renamed deprecatedAliases: #( #OldName ).
	alias := self globals associationAt: #OldName.
	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	self assert: (self globals associationAt: #OldName) identicalTo: alias.
	self assert: alias version equals: #Pharo14
]

{ #category : 'tests' }
DeprecatedVariableTest >> testDeclaringAnAliasOverAnotherGlobalWarns [

	self globals at: #OldName put: 42.
	self should: [ renamed deprecatedAliases: #( #OldName ) ] raise: Warning
]

{ #category : 'tests' }
DeprecatedVariableTest >> testKernelIsDecidedByThePackageOfTheClass [
	"The class is put in a DeprecatedN package, whose name decides alone. So this holds with or without the bootstrap baseline."

	| deprecation |
	(renamed packageOrganizer ensurePackage: #Deprecated15) addClass: renamed.
	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	deprecation := VariableDeprecation new
		               variable: (self globals associationAt: #OldName);
		               yourself.
	self deny: deprecation isKernel
]

{ #category : 'tests' }
DeprecatedVariableTest >> testReadingAnAliasAnswersTheClass [

	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	self compileReaderOf: 'OldName'.
	self assert: (self readWithRewriting: NeverRewriteDeprecation) identicalTo: renamed
]

{ #category : 'tests' }
DeprecatedVariableTest >> testReadingAnAliasSignalsItsDeprecation [

	| texts |
	renamed deprecatedAliases: #( #OldName ) in: #Pharo14.
	self compileReaderOf: 'OldName'.
	texts := self deprecationsWhileReading.
	self assert: texts size equals: 1.
	self assert: (texts first includesSubstring:
		 'The name OldName used in ' , reader name , '>>#readAlias has been deprecated. Use ' , renamed name , ' instead.')
]

{ #category : 'tests' }
DeprecatedVariableTest >> testRedefinedSubclassOfAnAliasKeepsTheAlias [
	"Redefining a class, as adding a slot does, keeps the alias its definition names its superclass by: the installer migrates the old class to the new one, its properties included"

	| subclass redefined |
	subclass := self subclassOfAnAlias.
	redefined := self class classInstaller update: subclass to: [ :builder | builder slots: #( #added ) ].

	self assert: redefined slotNames equals: #( #added ).
	self assert: redefined superclassNameForDefinition equals: #OldName
]

{ #category : 'tests' }
DeprecatedVariableTest >> testSubclassNamingItsSuperclassByItsNameForgetsTheAlias [
	"A subclass defined again with a definition that names its superclass by its own name, as when its package migrates, no longer keeps the alias"

	| subclass |
	subclass := self class classInstaller
		            update: self subclassOfAnAlias
		            to: [ :builder | builder superclassBinding: (self globals associationAt: renamed name) ].

	self assert: subclass superclassNameForDefinition equals: renamed name
]

{ #category : 'tests' }
DeprecatedVariableTest >> testSubclassOfAnAliasGivenOnlyItsSuperclassForgetsTheAlias [
	"A definition that gives only the superclass, as evaluating a fluid definition in the browser does, does not know the name it was written with: the class keeps no alias"

	| subclass |
	subclass := self subclassOfAnAlias.
	subclass := classFactory make: [ :builder |
		            builder
			            name: subclass name;
			            superclass: renamed ].

	self assert: subclass superclassNameForDefinition equals: renamed name
]

{ #category : 'tests' }
DeprecatedVariableTest >> testSubclassOfAnAliasKeepsTheAliasInItsDefinition [
	"Loading a subclass of an alias must not rename the superclass in its definition: the alias works during its whole compatibility period, so the code of the subclass is shown and saved as written"

	| subclass |
	subclass := self subclassOfAnAlias.

	self assert: (subclass definitionString lines first beginsWith: 'OldName << #' , subclass name)
]

{ #category : 'tests' }
DeprecatedVariableTest >> testSubclassOfAnAliasThatIsNotDeprecatedNamesTheClass [
	"Only deprecated aliases are kept: another global bound to a class is a plain name of it, and the definition names the class"

	| subclass |
	self globals at: #OtherName put: renamed.
	subclass := classFactory make: [ :builder |
		            builder
			            superclass: renamed;
			            superclassBinding: (self globals associationAt: #OtherName) ].

	self assert: subclass superclassNameForDefinition equals: renamed name
]
