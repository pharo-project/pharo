Class {
	#name : 'ReGeneratePrintOnDriverTest',
	#superclass : 'ReDriverTest',
	#instVars : [
		'testingEnvironment'
	],
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'private' }
ReGeneratePrintOnDriverTest >> classForPrintOn [
	"Answer the <Class> which will be used to generate printOn: method"

	^ ReExampleWithAccessors 
]

{ #category : 'tests' }
ReGeneratePrintOnDriverTest >> testGeneratePrintOn [

	| driver rbClass driverChanges dialog |

	testingEnvironment := RBClassEnvironment class: self classForPrintOn. 	

	driver := ReGeneratePrintOnDriver new. 
	self setUpDriver: driver.
	driver scopes: { testingEnvironment }.
	rbClass := testingEnvironment class.

	self deny: (driver targetClass definesMethod: #printOn:).

	dialog := StSelectMultipleDialogMock new
		          selectedItems: #( #instVar1 #instVar2 );
		          yourself.
	driver application: (StApplicationForRefactorDriverMock new
			 selectMultipleDialog: dialog;
			 yourself).
	driver runRefactoring.
	self assertCollection: dialog items hasSameElements: self classForPrintOn instVarNames.
	driverChanges := driver refactoring changes.


	self 
		assert: driverChanges changes size 
		equals: 1.
	self assertEmpty: driver refactoring failedApplicabilityPreconditions.
	self 
		assert: (driverChanges changes select: [ : amc | amc selector = #printOn: ]) size
		equals: 1.
]
