"
I test variable rename changes and their dependent method changes.
"
Class {
	#name : 'ReRenameVariableChangeTest',
	#superclass : 'AbstractEnvironmentTestCase',
	#category : 'Refactoring-Changes-Tests',
	#package : 'Refactoring-Changes-Tests'
}

{ #category : 'tests' }
ReRenameVariableChangeTest >> testDependentMethodChangesRemainAccessible [

    | changes renameChange methodChanges methodChange |

    changes := ReChangeManager changeFactory
        compositeRefactoryChangeNamed: 'testing'.

    renameChange := changes
        renameInstanceVariable: 'instVar'
        to: 'renamedVar'
        in: ReChangeMock.

    methodChanges := ReChangeManager changeFactory
        compositeRefactoryChangeNamed: 'Update methods'.

    methodChange := methodChanges
        compile: 'getValue ^ renamedVar'
        in: ReChangeMock.

    renameChange addChange: methodChanges.

    self assert: renameChange dependentChanges size equals: 1.
    self assert: renameChange dependentChanges first
        identicalTo: methodChange.
    self assert: (changes changesToDisplayIn: nil) size equals: 1.
    self assert: (changes changesToDisplayIn: nil) first
        identicalTo: renameChange
]

{ #category : 'tests' }
ReRenameVariableChangeTest >> testDependentMethodsExecuteOnce [

    | changes renameChange methodChanges displayedChanges count |

    changes := ReChangeManager changeFactory
        compositeRefactoryChangeNamed: 'testing'.

    renameChange := changes
        renameInstanceVariable: 'instVar'
        to: 'renamedVar'
        in: ReChangeMock.

    methodChanges := ReChangeManager changeFactory
        compositeRefactoryChangeNamed: 'Update methods'.

    methodChanges
        compile: 'getValue ^ renamedVar' in: ReChangeMock;
        compile: 'setValue: aValue renamedVar := aValue' in: ReChangeMock.

    renameChange addChange: methodChanges.

    displayedChanges := ReCompositeChange new.
    displayedChanges onSystemEnvironment: changes onSystemEnvironment.
    displayedChanges changes: (changes changesToDisplayIn: nil).

    count := 0.

    self class codeChangeAnnouncer suspendAllWhile: [
        | undo |

        undo := displayedChanges executeNotifying: [
            count := count + 1 ].

        [
            self assert: count equals: 2.
            self assert: (ReChangeMock instVarNames includes: 'renamedVar').
            self assert: (ReChangeMock includesSelector: #getValue).
            self assert: (ReChangeMock includesSelector: #setValue:)
        ] ensure: [ undo execute ] ].

    self assert: (ReChangeMock instVarNames includes: 'instVar').
    self deny: (ReChangeMock instVarNames includes: 'renamedVar').
    self deny: (ReChangeMock includesSelector: #getValue).
    self deny: (ReChangeMock includesSelector: #setValue:)
]
