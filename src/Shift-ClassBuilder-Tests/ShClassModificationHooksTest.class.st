"
I check when a class modification calls the hooks of the builder enhancer of a class, and what their failure does. A `ShHooksEnhancerMock` builds the class.
"
Class {
	#name : 'ShClassModificationHooksTest',
	#superclass : 'ShClassModificationTest',
	#category : 'Shift-ClassBuilder-Tests-Installer',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Installer'
}

{ #category : 'running' }
ShClassModificationHooksTest >> setUp [

	super setUp.
	root := classFactory make: [ :builder |
		        builder
			        name: #ShClassWithHooks;
			        slots: #( a b ) ]
]

{ #category : 'running' }
ShClassModificationHooksTest >> tearDown [

	ShHooksEnhancerMock whenHookCalledDo: nil.
	super tearDown
]

{ #category : 'tests' }
ShClassModificationHooksTest >> testExceptionOfAHookAfterTheReplacementIsSignalledAtTheEnd [
	"The become replaced the classes: the modification goes on to its end, then the error reaches the caller. The hook runs in another process: a caller that resumes the warnings does not see its warning"

	{
		ShInjectedError.
		Warning } do: [ :exceptionClass |
			| slotName finishError |
			slotName := #z , exceptionClass name.
			ShHooksEnhancerMock whenHookCalledDo: [ :selector :class | selector = #afterInstallingClass: ifTrue: [ exceptionClass signal ] ].

			[
				[
					self redefine: root slots: {
						#a.
						slotName } ] on: Warning do: [ :warning | warning resume ] ] on: ShClassModificationFinishError do: [ :error | finishError := error ].

			self assert: (finishError errors collect: [ :error | error class ]) asArray equals: { exceptionClass }.
			self assert: (root hasSlotNamed: slotName).
			self assertHierarchyIsConsistent ]
]

{ #category : 'tests' }
ShClassModificationHooksTest >> testHooksAreCalledBeforeAndAfterTheReplacement [
	"The hooks of before Pharo 15 too: a package loaded after the class installer can still have a builder enhancer that defines them"

	| calls |
	calls := OrderedCollection new.
	ShHooksEnhancerMock whenHookCalledDo: [ :selector :class | calls add: selector -> class instVarNames ].

	self redefine: root slots: #( a z ).

	self assert: calls asArray equals: {
		(#beforeReplacingClass: -> #( a b )).
		(#beforeMigratingClass:installer: -> #( a b )).
		(#afterInstallingClass: -> #( a z )).
		(#afterMigratingClass:installer: -> #( a z )) }
]

{ #category : 'tests' }
ShClassModificationHooksTest >> testHooksAreCalledForANewClass [
	"The hooks of before Pharo 15 too. No class is replaced: #beforeReplacingClass: is not called"

	| calls |
	calls := OrderedCollection new.
	root removeFromSystem.
	ShHooksEnhancerMock whenHookCalledDo: [ :selector :class |
		self assert: class isNil.
		calls add: selector ].

	classFactory make: [ :builder | builder name: #ShClassWithHooks ].

	self assert: calls asArray equals: #( beforeMigratingClass:installer: afterInstallingClass: afterMigratingClass:installer: )
]
