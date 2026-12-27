"
I run a BaselineOf without installing it. From its Monticello definitions I compile an anonymous subclass of BaselineOf, installed nowhere, and ask Metacello for the version spec it builds on this image (so `for:` blocks are resolved for this platform). I also inspect its methods without running them: what it asks the image, the removed Metacello API it uses, its platform blocks, its minimum Pharo, its replaces.

When I know where the baseline is read from (repository:tag/path), a baseline asking where it is loaded from (packageRepositoryURLForSpec:, or the older packageRepositoryURL) gets that, as when Metacello loads it from there: a project of the same repository then stays at the version read.

requirementsInto: gives an MetacelloMVSBaselineReading the baseline class and its version spec; the reading expands groups from them.
"
Class {
	#name : 'MetacelloBaselineSandbox',
	#superclass : 'Object',
	#instVars : [
		'definitions',
		'repositoryString'
	],
	#category : 'Metacello-Core',
	#package : 'Metacello-Core'
}

{ #category : 'instance creation' }
MetacelloBaselineSandbox class >> onDefinitions: aCollection [
	"The Monticello definitions of a BaselineOf class, whatever format they were read from"

	^ self new setDefinitions: aCollection
]

{ #category : 'instance creation' }
MetacelloBaselineSandbox class >> onDefinitions: aCollection repository: aRepositoryString [

	^ (self onDefinitions: aCollection)
		  setRepositoryString: aRepositoryString;
		  yourself
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> anonymousSubclassOf: aClass named: aSymbol with: aBlock [
	"A subclass of aClass named aSymbol, installed nowhere. The class builder looks the name up in the environment it installs into, even for an anonymous class, and would update a class of that name in the image: it builds in an empty environment instead. The class then gets the image's environment back, so that its methods compile against the image's globals.
	Before Pharo 14 the builder has no installing environment. Only the bootstrap reads baselines in such an image, and that image is thrown away after the bootstrap, so a class of that name may be updated there.
	The empty environment is an instance of the class of the image's globals, not of a class named here: SystemDictionary is deprecated in Pharo 15, and SystemEnvironment may be missing from the image that runs the bootstrap"

	| class |
	class := Smalltalk anonymousClassInstaller make: [ :builder |
		         SystemVersion current major < 14 ifFalse: [ builder installingEnvironment: Smalltalk globals class new ].
		         builder
			         superclass: aClass;
			         name: aSymbol.
		         aBlock value: builder ].
	class environment: Smalltalk globals.
	^ class
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> baselineClass [
	"An anonymous subclass of BaselineOf with the variables and methods of my definitions, installed nowhere: a class of the same name in the image is neither used nor changed, and its methods are neither logged nor announced (see compileSilently:in:classified:). The extensions the baseline package makes to other classes are left out: compiled here they would land in the wrong class, and in a package of the image"

	| classDefinition baselineClass |
	classDefinition := definitions detect: [ :each | each isClassDefinition ].
	baselineClass := self anonymousSubclassOf: self repositorySuperclass named: classDefinition className with: [ :builder |
			                 builder
				                 slots: (classDefinition instVarNames collect: [ :each | each asSymbol asSlot ]);
				                 classSlots: (classDefinition classInstVarNames collect: [ :each | each asSymbol asSlot ]);
				                 sharedVariablesFromString: (' ' join: classDefinition classVarNames) ].
	definitions do: [ :each |
			(each isMethodDefinition and: [ each className = classDefinition className ]) ifTrue: [
					self
						compileSilently: each source
						in: (each classIsMeta
							 ifTrue: [ baselineClass class ]
							 ifFalse: [ baselineClass ])
						classified: each category ] ].
	^ baselineClass
]

{ #category : 'private' }
MetacelloBaselineSandbox >> compileSilently: aString in: aBehavior classified: aProtocol [
	"Compile aString in aBehavior, a class installed nowhere, without logging it in the changes file nor announcing it: Epicea and the tools would take it for a change of the class of that name in the image.
	Pharo does this itself for anonymous classes, but only for those without a name (isAnonymous). Mine keep their name, so that they print and label the project as the baseline they come from.
	The variant without notifying: comes from OpalCompiler-Core: the one with it lives in OpalCompiler-UI, absent from the images Metacello loads in"

	SystemAnnouncer uniqueInstance suspendAllWhile: [
		aBehavior
			compile: aString
			classified: aProtocol
			withStamp: nil
			logSource: false ]
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> copiesProjects [
	"Whether the baseline aliases a project with project:copyFrom:with:, a second name for the same requirement"

	self methodASTsDo: [ :ast | (ast sentMessages includes: #project:copyFrom:with:) ifTrue: [ ^ true ] ].
	^ false
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> imageQueries [
	"What the baseline asks the image to decide its dependencies, in its code (not its comments): the globals Smalltalk, SystemVersion, BaselineOfPharo, and the messages classNamed: and environment. Its requirements can then depend on the image that resolves them"

	| found |
	found := Set new.
	self methodASTsDo: [ :ast |
			(ast allChildren select: [ :node | node isVariable ]) do: [ :node |
				(#( #Smalltalk #SystemVersion #BaselineOfPharo ) includes: node name asSymbol) ifTrue: [ found add: node name asString ] ].
			(ast sentMessages select: [ :each |
				 { #classNamed:. #classNamed:ifPresent:. #classNamed:ifPresent:ifAbsent:. #environment } includes: each ]) do: [ :each |
				found add: each asString ] ].
	^ found asSortedCollection asArray
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> messageNodesDo: aBlock [

	self methodASTsDo: [ :ast | ast allChildren do: [ :node | node isMessage ifTrue: [ aBlock value: node ] ] ]
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> methodASTsDo: aBlock [

	definitions do: [ :each | each isMethodDefinition ifTrue: [ aBlock value: (OCParser parseMethod: each source) ] ]
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> platformBlocks [
	"The Pharo-specific attributes of for:do: blocks, such as #'pharo14.x'"

	| found |
	found := Set new.
	self messageNodesDo: [ :node |
			(node selector = #for:do: and: [ node arguments first isLiteralNode ]) ifTrue: [
					| attributes |
					attributes := node arguments first value.
					attributes isSymbol ifTrue: [ attributes := { attributes } ].
					attributes do: [ :each |
							(each isSymbol and: [ (each beginsWith: 'pharo') and: [ each anySatisfy: [ :char | char isDigit ] ] ]) ifTrue: [
								found add: each asString ] ] ] ].
	^ found asSortedCollection asArray
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> replacements [
	"What the baseline replaces with spec replace: 'Bloc' with: 'github://me/Bloc:v3.0.1-fix/src': project name -> repository string, literals only"

	| found |
	found := Dictionary new.
	self messageNodesDo: [ :node |
			(node selector = #replace:with: and: [ node arguments allSatisfy: [ :each | each isLiteralNode and: [ each value isString ] ] ])
				ifTrue: [ found at: node arguments first value put: node arguments last value ] ].
	^ found
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> repositorySuperclass [
	"BaselineOf, or an anonymous subclass of it answering where the baseline is loaded from: where I read it. A superclass, so that a baseline overriding these methods can still call super"

	| superclass |
	repositoryString ifNil: [ ^ BaselineOf ].
	superclass := self anonymousSubclassOf: BaselineOf named: #MetacelloMVSSandboxBaseline with: [ :builder |  ].
	self
		compileSilently: 'packageRepositoryURLForSpec: spec ^ ' , repositoryString printString in: superclass classified: 'mvs';
		compileSilently: 'packageRepositoryURL ^ ' , repositoryString printString in: superclass classified: 'mvs'.
	^ superclass
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> requirementsInto: aProjectVersion [
	"Give aProjectVersion the baseline class and its version spec on this platform, and answer the projects a load of the default groups requires, as project specs (see MetacelloMVSBaselineReading>>#referencesFor:into:)"

	aProjectVersion baselineClass: self baselineClass.
	^ aProjectVersion referencesFor: #(  ) into: aProjectVersion
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> setDefinitions: aCollection [

	definitions := aCollection
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> setRepositoryString: aString [

	repositoryString := aString
]

{ #category : 'reading' }
MetacelloBaselineSandbox >> usesRemovedMetacelloAPI [
	"Whether the baseline sends packageRepositoryURL, which Metacello no longer has (packageRepositoryURLForSpec: replaced it) and which only this sandbox still answers"

	self methodASTsDo: [ :ast | (ast sentMessages includes: #packageRepositoryURL) ifTrue: [ ^ true ] ].
	^ false
]
