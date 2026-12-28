Class {
	#name : 'FileouterTest',
	#superclass : 'TestCase',
	#instVars : [
		'fixtureName',
		'packageName'
	],
	#category : 'CodeExport-Tests-Base',
	#package : 'CodeExport-Tests',
	#tag : 'Base'
}

{ #category : 'helpers' }
FileouterTest >> fileInAgain: aClass [
	"Answer the class that comes back from its fileout"

	| contents |
	contents := self fileoutOf: aClass.
	self packageOrganizer removePackage: packageName.
	CodeImporter evaluateString: contents.
	^ self class environment at: fixtureName
]

{ #category : 'helpers' }
FileouterTest >> fileoutOf: aClass [

	^ String streamContents: [ :stream |
		  Fileouter new
			  addFullClass: aClass;
			  fileoutOnStream: stream ]
]

{ #category : 'running' }
FileouterTest >> setUp [
	"The name is new for each test, so that tearDown removes nothing else"

	super setUp.
	fixtureName := ('FileoutFixture' , UUID new asString36) asSymbol.
	packageName := fixtureName
]

{ #category : 'running' }
FileouterTest >> tearDown [

	self packageOrganizer removePackage: packageName.
	super tearDown
]

{ #category : 'tests' }
FileouterTest >> testFileInOfFileoutRestoresClass [

	| class definitions |
	class := (Object << fixtureName
		layout: VariableLayout;
		slots: { #plain . #special => FileouterMockSlot };
		sharedVariables: { #Shared };
		sharedPools: { ChronologyConstants };
		tag: 'Base';
		package: packageName) install.
	class class slots: { #classSlot }.
	definitions := { class definitionString . class class definitionString }.

	class := self fileInAgain: class.

	self assert: { class definitionString . class class definitionString } equals: definitions
]

{ #category : 'tests' }
FileouterTest >> testFileInOfFileoutRestoresNamesWithApostrophe [

	| class |
	packageName := 'John''s-' , fixtureName.
	class := (Object << fixtureName
		tag: 'O''Brien';
		package: packageName) install.

	class := self fileInAgain: class.

	self assert: class package name equals: packageName.
	self assert: class packageTag name equals: 'O''Brien'
]

{ #category : 'tests' }
FileouterTest >> testFileInOfFileoutRestoresTraitWithInitialize [
	"The instance side of a trait is not a class initializer"

	| trait |
	trait := (Trait << fixtureName package: packageName) install.
	trait compile: 'initialize super initialize'.
	trait compile: 'zork ^ 1'.

	trait := self fileInAgain: trait.

	self assertCollection: trait selectors hasSameElements: #( initialize zork )
]

{ #category : 'tests' }
FileouterTest >> testFileoutClassInitializer [

	| class initializer |
	class := (Object << fixtureName package: packageName) install.
	initializer := String cr , fixtureName , ' initialize'.

	class compile: 'initialize super initialize'.
	self deny: ((self fileoutOf: class) includesSubstring: initializer).

	class class compile: 'initialize'.
	self assert: ((self fileoutOf: class) includesSubstring: initializer)
]

{ #category : 'tests' }
FileouterTest >> testFileoutClassKeepsPackageTag [

	| class |
	class := (Object << fixtureName
		tag: 'Base';
		package: packageName) install.

	self assert: ((self fileoutOf: class) includesSubstring: 'tag: ''Base''')
]

{ #category : 'tests' }
FileouterTest >> testFileoutClassOnStream [
	| fileouter stream contents |
	fileouter := Fileouter new.
	fileouter addFullClass: Point.
	stream := String new writeStream.
	fileouter fileoutOnStream: stream.
	contents := stream contents.

	self assert: contents isNotEmpty.
	self assert: (contents includesSubstring: 'Object << #Point')
]

{ #category : 'tests' }
FileouterTest >> testFileoutMethodOnStream [
	| fileouter stream contents |
	fileouter := Fileouter new.
	fileouter addMethod: (Point >> #x).
	stream := String new writeStream.
	fileouter fileoutOnStream: stream.
	contents := stream contents.

	self assert: contents isNotEmpty.
	self assert: (contents includesSubstring: 'Point methodsFor:').
	self assert: (contents includesSubstring: 'x')
]

{ #category : 'tests' }
FileouterTest >> testFileoutPackagePutsPoolBeforeItsUsers [
	"Each class uses the one before as a pool. With several classes, the order is not right by chance"

	| pools definitions contents |
	pools := OrderedCollection new.
	1 to: 6 do: [ :index |
		pools add: ((SharedPool << (fixtureName , index asString) asSymbol)
			 sharedPools: (pools isEmpty
				  ifTrue: [ {  } ]
				  ifFalse: [ { pools last } ]);
			 package: packageName) install ].
	definitions := pools collect: [ :pool | pool name -> pool definitionString ].

	contents := String streamContents: [ :stream |
		            Fileouter new
			            addFullPackage: packageName asPackage;
			            fileoutOnStream: stream ].
	self packageOrganizer removePackage: packageName.
	CodeImporter evaluateString: contents.

	definitions do: [ :definition |
		self assert: (self class environment at: definition key) definitionString equals: definition value ]
]

{ #category : 'tests' }
FileouterTest >> testFileoutPoolsThatUseEachOther [
	"The removal of the package, in tearDown, has to work too"

	| first second |
	first := (SharedPool << (fixtureName , 'A') asSymbol package: packageName) install.
	second := ((SharedPool << (fixtureName , 'B') asSymbol)
		           sharedPools: { first };
		           package: packageName) install.
	first := ((SharedPool << first name)
		          sharedPools: { second };
		          package: packageName) install.

	self
		assertCollection: (Fileouter new
			 addFullPackage: packageName asPackage;
			 sortBehaviors)
		hasSameElements: {
			first.
			second }
]
