Class {
	#name : 'ReGenerateEqualAndHashDriverTest',
	#superclass : 'ReDriverTest',
	#instVars : [
		'testingEnvironment'
	],
	#category : 'Refactoring-UI-Tests-Driver',
	#package : 'Refactoring-UI-Tests',
	#tag : 'Driver'
}

{ #category : 'tests' }
ReGenerateEqualAndHashDriverTest >> classForEqualAndHash [
	"Answer the <Class> which will be used to generate equal and hash methods"
	
	^ ReExampleWithAccessors 
]

{ #category : 'tests' }
ReGenerateEqualAndHashDriverTest >> classForEqualAndHashExistingImplementors [
	"Answer the <Class> which will be used to generate equal and hash methods"
	
	^ ReExampleWithEqualAndHash
]

{ #category : 'tests' }
ReGenerateEqualAndHashDriverTest >> testGenerateEqualAndHashExistingImplementors [

	| driver rbClass driverChanges dialog |

	testingEnvironment := RBClassEnvironment class: self classForEqualAndHashExistingImplementors. 	
	driver := ReGenerateEqualAndHashDriver new. 
	self setUpDriver: driver.
	driver scopes: { testingEnvironment }.
	rbClass := testingEnvironment class.

	self assert: (driver targetClass definesMethod: #hash).
	self assert: (driver targetClass definesMethod: #=).

	dialog := StSelectMultipleDialogMock new
		          selectedItems: #( #instVar1 #instVar2 );
		          yourself.
	driver application: (StApplicationForRefactorDriverMock new
			 selectMultipleDialog: dialog;
			 yourself).
	driver runRefactoring.
	self assertCollection: dialog items hasSameElements: self classForEqualAndHashExistingImplementors instVarNames.
	driverChanges := driver refactoring changes.

	self 
		assert: driverChanges changes size 
		equals: 2.
	self assertEmpty: driver refactoring failedApplicabilityPreconditions.
	self 
		assert: (driverChanges changes select: [ : amc | amc selector = #hash or: [ amc selector = #= ] ]) size
		equals: 2.

]

{ #category : 'tests' }
ReGenerateEqualAndHashDriverTest >> testGenerateEqualAndHashFirstGen [

	| driver rbClass driverChanges dialog |

	testingEnvironment := RBClassEnvironment class: self classForEqualAndHash.
	driver := ReGenerateEqualAndHashDriver new.
	self setUpDriver: driver.
	driver scopes: { testingEnvironment }.
	rbClass := testingEnvironment class.

	self deny: (driver targetClass definesMethod: #hash).
	
	dialog := StSelectMultipleDialogMock new
		          selectedItems: #( #instVar2 #instVar1 );
		          yourself.
	driver application: (StApplicationForRefactorDriverMock new
			 selectMultipleDialog: dialog;
			 yourself).
	driver runRefactoring.
	self assertCollection: dialog items hasSameElements: self classForEqualAndHash instVarNames.
	driverChanges := driver refactoring changes.
	self 
		assert: driverChanges changes size 
		equals: 2.
	self assertEmpty: driver refactoring failedApplicabilityPreconditions.
	self 
		assert: (driverChanges changes select: [ : amc | amc selector = #hash or: [ amc selector = #= ] ]) size
		equals: 2.

	testingEnvironment ifNotNil: [ 
		testingEnvironment classesDo: [ : cls |
			(cls includesSelector: #=)
				ifTrue: [ cls removeSelector: #= ].
			(cls includesSelector: #hash)
				ifTrue: [ cls removeSelector: #hash ] ] ].

]
