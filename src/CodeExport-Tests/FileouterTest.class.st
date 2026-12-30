Class {
	#name : 'FileouterTest',
	#superclass : 'TestCase',
	#instVars : [
		'fixtureName',
		'packageName',
		'environment'
	],
	#category : 'CodeExport-Tests-Base',
	#package : 'CodeExport-Tests',
	#tag : 'Base'
}

{ #category : 'helpers' }
FileouterTest >> fileInAgain: aClass [
	"Write the fileout of the class, remove the class, and file the text in. Answer the class that comes back, for the test to check that nothing is lost.
	The text names no environment, so the class comes back in the one of the system"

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

{ #category : 'helpers' }
FileouterTest >> installForTest: aClassBuilder [
	"Install the class in the environment of the test, for a test that files nothing in. Its superclass has to be anonymous, for a class of the system not to keep it as a subclass"

	^ aClassBuilder
		  installingEnvironment: environment;
		  package: packageName;
		  install
]

{ #category : 'running' }
FileouterTest >> setUp [
	"Filing in installs the class in the system. The name is new for each test, so that tearDown removes nothing else"

	super setUp.
	fixtureName := ('FileoutFixture' , UUID new asString36) asSymbol.
	packageName := fixtureName.
	environment := SystemEnvironment new.
	"Its own announcer, for the system not to register the packages"
	environment codeChangeAnnouncer: SystemAnnouncer new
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
	class := self installForTest: Object newAnonymousSubclass << fixtureName.
	initializer := String cr , fixtureName , ' initialize'.

	class compile: 'initialize super initialize'.
	self deny: ((self fileoutOf: class) includesSubstring: initializer).

	class class compile: 'initialize'.
	self assert: ((self fileoutOf: class) includesSubstring: initializer)
]

{ #category : 'tests' }
FileouterTest >> testFileoutClassKeepsPackageTag [

	| class |
	class := self installForTest: (Object newAnonymousSubclass << fixtureName tag: 'Base').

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

	| pools |
	pools := OrderedCollection new.
	1 to: 6 do: [ :index |
		pools add: (self installForTest: (SharedPool newAnonymousSubclass << (fixtureName , index asString) asSymbol sharedPools: (pools isEmpty
					  ifTrue: [ {  } ]
					  ifFalse: [ { pools last } ]))) ].

	self
		assert: (Fileouter new
				 addFullPackage: pools first package;
				 sortBehaviors)
		equals: pools
]

{ #category : 'tests' }
FileouterTest >> testFileoutPoolsThatUseEachOther [

	| superclass first second |
	superclass := SharedPool newAnonymousSubclass.
	first := self installForTest: superclass << (fixtureName , 'A') asSymbol.
	second := self installForTest: (superclass << (fixtureName , 'B') asSymbol sharedPools: { first }).
	first := self installForTest: (superclass << first name sharedPools: { second }).

	self
		assertCollection: (Fileouter new
			 addFullPackage: first package;
			 sortBehaviors)
		hasSameElements: {
			first.
			second }
]
