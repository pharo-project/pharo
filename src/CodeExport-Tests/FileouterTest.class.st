Class {
	#name : 'FileouterTest',
	#superclass : 'TestCase',
	#category : 'CodeExport-Tests-Base',
	#package : 'CodeExport-Tests',
	#tag : 'Base'
}

{ #category : 'helpers' }
FileouterTest >> fileoutOf: aClass [

	^ String streamContents: [ :stream |
		  Fileouter new
			  addFullClass: aClass;
			  fileoutOnStream: stream ]
]

{ #category : 'running' }
FileouterTest >> tearDown [

	self packageOrganizer removePackage: 'Fileout-Fixture'.
	super tearDown
]

{ #category : 'tests' }
FileouterTest >> testFileInOfFileoutRestoresClass [

	| class definitions contents |
	class := (Object << #FileoutTestFixture
		layout: VariableLayout;
		slots: { #plain . #special => ObservableSlot };
		sharedVariables: { #Shared };
		sharedPools: { ChronologyConstants };
		tag: 'Base';
		package: 'Fileout-Fixture') install.
	class class slots: { #classSlot }.
	definitions := { class definitionString . class class definitionString }.
	contents := self fileoutOf: class.
	self packageOrganizer removePackage: 'Fileout-Fixture'.

	CodeImporter evaluateString: contents.

	class := self class environment at: #FileoutTestFixture.
	self assert: { class definitionString . class class definitionString } equals: definitions
]

{ #category : 'tests' }
FileouterTest >> testFileoutClassKeepsPackageTag [

	| class |
	class := (Object << #FileoutTestFixture
		tag: 'Base';
		package: 'Fileout-Fixture') install.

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
