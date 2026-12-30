"
A ReRenameClassDriver2Test is a test class for testing the behavior of ReRenameClassDriver2
"
Class {
	#name : 'ReRenameClassDriver2Test',
	#superclass : 'TestCase',
	#category : 'Refactoring-UI-Tests-Driver',
	#package : 'Refactoring-UI-Tests',
	#tag : 'Driver'
}

{ #category : 'helpers' }
ReRenameClassDriver2Test >> classesWithUpdatedReferencesBy: driver [

	| renameChange |
	renameChange := driver changes changes detect: [ :change | change class = ReRenameClassChange ].
	^ renameChange changes collect: [ :change | change changeClassName ]
]

{ #category : 'helpers' }
ReRenameClassDriver2Test >> scope [

	^ RBClassEnvironment classes: {
			  Object.
			  ReClassToBeRenamed.
			  ReClassToBeRenamedChild.
			  ReClassWithSharedVarAndRefToRenamingClass }
]

{ #category : 'tests' }
ReRenameClassDriver2Test >> testBrowseMethodsShowsTheMethodsThatWouldBeShadowed [

	| driver messageList tools shownMethods |
	messageList := MockObject new.
	messageList
		on: #browse:title:from:
		withArguments: { MockObject any. MockObject any. MockObject any }
		verify: [ :methods :title :aClass | shownMethods := methods ].
	tools := ToolRegistry new.
	tools register: messageList as: #messageList.

	driver := ReRenameClassDriver2 new
		          oldName: #ReClassToBeRenamedChild;
		          newName: #SharedVar;
		          scopes: { (RBClassEnvironment classes: {
						          ReClassToBeRenamed.
						          ReClassToBeRenamedChild }) };
		          application: (StApplicationForRefactorDriverMock new tools: tools);
		          yourself.
	driver createAndSetNewRefactoring.
	driver checkBehaviorPreconditions.
	driver browseMethods.

	self assertCollection: (driver refactoring violations collect: [ :method | method selector ]) hasSameElements: #( checkBehaviorPrecondition ).
	self verify: messageList.
	self assertCollection: shownMethods hasSameElements: { (ReClassToBeRenamed >> #checkBehaviorPrecondition) }
]

{ #category : 'tests' }
ReRenameClassDriver2Test >> testChangesAfterReconfiguration [

	| driver firstRefactoring firstChanges secondChanges |

	driver := ReRenameClassDriver2 new
		oldName: #ReClassToBeRenamed;
		newName: #NewName;
		scopes: { self scope };
		yourself.

	driver createAndSetNewRefactoring.
	firstRefactoring := driver refactoring.
	firstChanges := driver changes.

	driver newName: #AnotherNewName.
	driver createAndSetNewRefactoring.
	secondChanges := driver changes.

	self deny: firstRefactoring identicalTo: driver refactoring.
	self deny: firstChanges changes isEmpty.
	self deny: secondChanges changes isEmpty.
	self deny: firstChanges identicalTo: secondChanges.

	self assert: (firstChanges changes anySatisfy: [ :change |
		change class = ReRenameClassChange and: [
			change newName = #NewName ] ]).

	self assert: (secondChanges changes anySatisfy: [ :change |
		change class = ReRenameClassChange and: [
			change newName = #AnotherNewName ] ])
]

{ #category : 'tests' }
ReRenameClassDriver2Test >> testChangesCanBeRequestedTwice [

	| driver firstChanges secondChanges |

	driver := ReRenameClassDriver2 new
		oldName: #ReClassToBeRenamed;
		newName: #NewName;
		scopes: { self scope };
		yourself.

	driver createAndSetNewRefactoring.

	firstChanges := driver changes.
	secondChanges := driver changes.

	self deny: firstChanges changes isEmpty.
	self assert: firstChanges identicalTo: secondChanges
]

{ #category : 'tests' }
ReRenameClassDriver2Test >> testDetectsBehaviorPreservingPrecondition [
    "Verify that the driver detects a behavior-preserving precondition violation."

    | driver |

    driver := ReRenameClassDriver2 new
        oldName: #ReClassToBeRenamedChild;
        newName: #SharedVar;
        scopes: { self scope };
        configureRefactoring.

    driver createAndSetNewRefactoring.

    self assert: driver hasFailedBehaviorPreservingPreconditions.
]

{ #category : 'tests' }
ReRenameClassDriver2Test >> testInvalidNewClassNameFails [
"Verify that renaming a class to an invalid class name fails the applicability preconditions."

	| driver |

	driver := ReRenameClassDriver2 new.
	driver
		oldName: #ReClassToBeRenamed;
		newName: #newClass;
		scopes: { self scope };
		configureRefactoring.

	driver createAndSetNewRefactoring.

	self deny: driver applicabilityPreconditionsAreSatisfied.
	self deny: driver checkApplicabilityPreconditions isEmptyOrNil 
]

{ #category : 'tests' }
ReRenameClassDriver2Test >> testNewNameOfClassOutsideScopeFails [

	| driver |
	driver := ReRenameClassDriver2 new
		          oldName: #ReClassToBeRenamed;
		          newName: #OrderedCollection;
		          scopes: { self scope };
		          yourself.

	driver createAndSetNewRefactoring.

	self deny: driver applicabilityPreconditionsAreSatisfied
]

{ #category : 'tests' }
ReRenameClassDriver2Test >> testReferencesAreSearchedInAllScopes [

	| driver |
	driver := ReRenameClassDriver2 new
		          oldName: #ReClassToBeRenamed;
		          newName: #NewName;
		          scopes: {
				          (RBClassEnvironment classes: { ReClassToBeRenamed }).
				          (RBClassEnvironment classes: { ReClassWithSharedVarAndRefToRenamingClass }) };
		          yourself.

	driver createAndSetNewRefactoring.

	self assert: ((self classesWithUpdatedReferencesBy: driver) includes: #ReClassWithSharedVarAndRefToRenamingClass)
]

{ #category : 'tests' }
ReRenameClassDriver2Test >> testReferencesOutsideScopeAreNotChanged [

	| driver |
	driver := ReRenameClassDriver2 new
		          oldName: #ReClassToBeRenamed;
		          newName: #NewName;
		          scopes: { (RBClassEnvironment classes: { ReClassToBeRenamed }) };
		          yourself.

	driver createAndSetNewRefactoring.

	self deny: ((self classesWithUpdatedReferencesBy: driver) includes: #ReClassWithSharedVarAndRefToRenamingClass)
]

{ #category : 'tests' }
ReRenameClassDriver2Test >> testValidRenameClassPreconditions [
"Verify that renaming a class to a valid name passes the applicability preconditions."

	| driver |

	driver := ReRenameClassDriver2 new.
	driver
		oldName: #ReClassToBeRenamed;
		newName: #NewName;
		scopes: { self scope };
		configureRefactoring.

	driver createAndSetNewRefactoring.

	self assert: driver applicabilityPreconditionsAreSatisfied 
]
