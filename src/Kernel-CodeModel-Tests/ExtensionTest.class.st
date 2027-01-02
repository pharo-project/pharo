Class {
	#name : 'ExtensionTest',
	#superclass : 'AbstractExtensionTest',
	#instVars : [
		'userClass',
		'extensionOnObject',
		'definerPackage2',
		'objectClass',
		'pointClass',
		'extensionOnPoint'
	],
	#category : 'Kernel-CodeModel-Tests-Extensions',
	#package : 'Kernel-CodeModel-Tests',
	#tag : 'Extensions'
}

{ #category : 'running' }
ExtensionTest >> setUp [

	super setUp.

	objectClass := self createClassNamed: #MyObject superclass: isolatingRoot package: userPackage.
	pointClass := self createClassNamed: #MyPoint superclass: objectClass package: userPackage.

	extensionOnPoint := self createExtensionNamed: #ExtensionOfPoint forBehavior: pointClass inPackage: definerPackage.
	extensionOnObject := self createExtensionNamed: #ExtensionOfObject forBehavior: objectClass inPackage: definerPackage.

	userClass := self createClassNamed: #MyUserClass superclass: objectClass package: userPackage
]

{ #category : 'tests - semantic' }
ExtensionTest >> test01ExtensionKnowsExtendedClass [

	self assert: extensionOnObject extendedClass == objectClass
]

{ #category : 'tests - runtime' }
ExtensionTest >> test01NewScopedSelectorHasNoExternalUsers [

	| scopedSelector |		
	scopedSelector := definerPackage defineScopedSelector: #newSelector.
	
	self assert: scopedSelector extendedBehaviors isEmpty
]

{ #category : 'tests - semantic' }
ExtensionTest >> test02ExtensionIsPresentInEnvironment [

	self assert: (environment at: #ExtensionOfObject) == extensionOnObject
]

{ #category : 'tests - runtime' }
ExtensionTest >> test03LookupNonExtendedSelectorReturnsGlobalSelector [

	self assert: (userPackage visibleSelectorForSymbol: #maybeExtension) == #maybeExtension
]

{ #category : 'tests - runtime' }
ExtensionTest >> test04LookupExtendedSelectorInDefinerReturnsScopedSelector [

	| scopedSelector |
	"We define a extension method, which defines a scoped selector in the selector namespace"
	self compile: 'extensionMethod ^ 42' on: extensionOnObject.

	scopedSelector := definerPackage visibleSelectorForSymbol: #extensionMethod.
	self assert: scopedSelector isScopedSelector.
	self assert: scopedSelector symbol equals: #extensionMethod.
	self assert: scopedSelector owner equals: definerPackage
]

{ #category : 'tests - runtime' }
ExtensionTest >> test05LookupExtendedSelectorInUserReturnsScopedSelector [

	| scopedSelector |
	"We define a extension method, which defines a scoped selector in the selector namespace"
	self compile: 'extensionMethod ^ 42' on: extensionOnObject.
	userPackage addExtensionImport: extensionOnObject.

	scopedSelector := userPackage visibleSelectorForSymbol: #extensionMethod.
	self assert: scopedSelector isScopedSelector.
	self assert: scopedSelector symbol equals: #extensionMethod.
	self assert: scopedSelector owner equals: userPackage
]

{ #category : 'tests - semantic' }
ExtensionTest >> test06ExtensionsInTheSamePackageSeeEachOther [

	| receiver |
	self compile: 'extension2 ^ 42' on: extensionOnObject.
	self compile: 'extension1 ^ self extension2' on: extensionOnObject.

	receiver := objectClass new.
	self assert: (receiver perform: (definerPackage visibleSelectorForSymbol: #extension1)) equals: 42
]

{ #category : 'tests - semantic' }
ExtensionTest >> test07ExtensionsInTheSamePackageSeeEachOtherIfDefinedBackwards [

	| receiver |
	self compile: 'extension1 ^ self extension2' on: extensionOnObject.
	self compile: 'extension2 ^ 42' on: extensionOnObject.

	receiver := objectClass new.
	self assert: (receiver perform: (definerPackage visibleSelectorForSymbol: #extension1)) equals: 42
]

{ #category : 'tests - semantic' }
ExtensionTest >> test08RecursiveExtensionSeesItself [

	| receiver |
	self compile: 'factorial: n ^ n == 0 ifTrue: [1] ifFalse: [n * (self factorial: n - 1)]' on: extensionOnObject.

	receiver := objectClass new.
	self assert: (receiver perform: (definerPackage visibleSelectorForSymbol: #factorial:) with: 5) equals: 120
]

{ #category : 'tests - semantic' }
ExtensionTest >> test09ExtensionIsNotVisibleIfNotImported [

	| receiver |
	self compile: 'extensionMethod ^ 42' on: extensionOnObject.
	self compile: 'userMethod ^ self extensionMethod' on: userClass.

	receiver := userClass new.
	[
		receiver perform: #userMethod.
		self fail ]
		on: MessageNotUnderstood
		do: [ :dnu |
				self assert: dnu receiver == receiver.
				self assert: dnu message selector equals: #extensionMethod ]
]

{ #category : 'tests - semantic' }
ExtensionTest >> test10ExtensionIsVisibleIfImported [

	| receiver |		
	self compile: 'extensionMethod ^ 42' on: extensionOnObject.
	self compile: 'userMethod ^ self extensionMethod' on: userClass.

	userPackage addExtensionImport: extensionOnObject.
	
	receiver := userClass new.
	self assert: (receiver perform: #userMethod) equals: 42
]

{ #category : 'tests - semantic' }
ExtensionTest >> test11ExtensionsArePolymorphicWithBaseSelectors [

	| userInstance |
	self compile: 'asString ^ ''This is not an extension''' on: objectClass.
	self compile: 'asString ^ ''youpiii''' on: extensionOnPoint.
	self compile: 'scopedUser: anObject
		^ anObject asString' on: userClass.

	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new.

	self assert: (userInstance perform: #scopedUser: with: pointClass new) equals: 'youpiii'.
	self assert: (userInstance perform: #scopedUser: with: objectClass new) equals: 'This is not an extension'.
		
	"Not visible if not imported"
	self assert: pointClass new asString equals: 'This is not an extension'.

]

{ #category : 'tests - runtime' }
ExtensionTest >> test12ExtensionDefinesSelectorWithExtendedClass [

	self compile: 'extensionMethod ^ 42' on: extensionOnObject.
	
	"Now userMethod has executed, and a scoped selector for #extensionMethod has been installed in Object"
	self assert: ((definerPackage visibleSelectorForSymbol: #extensionMethod) extendedBehaviors includes: objectClass)
]

{ #category : 'tests - semantic' }
ExtensionTest >> test12ExtensionsArePolymorphicBetweenThem [

	| userInstance |
	definerPackage2 := Package named: 'Definer2'.
	self compile: 'foo ^ 10' on: extensionOnObject.
	self compile: 'foo ^ 42' on: extensionOnPoint.
	self
		compile: 'scopedUser: anObject
		^ anObject foo'
		on: userClass.

	userPackage addExtensionImport: extensionOnObject.
	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new.

	self assert: (userInstance perform: #scopedUser: with: pointClass new) equals: 42.
	self assert: (userInstance perform: #scopedUser: with: objectClass new) equals: 10
]

{ #category : 'tests - semantic' }
ExtensionTest >> test13ConflictingExtensionsThrowError [

	| userInstance anotherExtensionOnObject |
	definerPackage2 := Package named: 'Definer2'.
	anotherExtensionOnObject := self
		                            createExtensionNamed: #AnotherExtensionOnObject
		                            forBehavior: objectClass
		                            inPackage: definerPackage2.

	self compile: 'foo ^ 10' on: extensionOnObject.
	self compile: 'foo ^ 42' on: anotherExtensionOnObject.
	self
		compile: 'scopedUser: anObject
		^ anObject foo'
		on: userClass.

	userPackage addExtensionImport: extensionOnObject.
	userPackage addExtensionImport: anotherExtensionOnObject.
	userInstance := userClass new.

	self
		should: [ userInstance perform: #scopedUser: with: objectClass new ]
		raise: ExtensionConflictError
		with: [ :ex | self assert: ex messageText equals: 'Conflict: extension overwrites method #foo in MyObject' ]
]

{ #category : 'tests - runtime' }
ExtensionTest >> test13ExtensionDoesNotDefineAliasBeforeSend [

	| userInstance scopedSelector |
	self compile: 'asString ^ ''youpiii''' on: extensionOnPoint.
	self compile: 'scopedUser: anObject
		^ anObject asString' on: userClass.

	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new.

	scopedSelector := userPackage visibleSelectorForSymbol: #asString.
	self assert: scopedSelector isScopedSelector.
	self assert: (objectClass lookupSelector: scopedSelector) isNil
]

{ #category : 'tests - runtime' }
ExtensionTest >> test14DefinerAndUserSelectorAreNotTheSame [

	| definerScopedSelector userScopedSelector |
	self compile: 'asString ^ ''youpiii''' on: extensionOnPoint.

	userPackage addExtensionImport: extensionOnPoint.

	definerScopedSelector := definerPackage visibleSelectorForSymbol: #asString.
	userScopedSelector := userPackage visibleSelectorForSymbol: #asString.

	self deny: definerScopedSelector == userScopedSelector
]

{ #category : 'tests - semantic' }
ExtensionTest >> test14ExtensionSuperSends [

	| userInstance |

	self compile: 'foo ^ 10' on: extensionOnObject.
	self compile: 'foo ^ super foo + 1' on: extensionOnPoint.
	self compile: 'scopedUser: anObject
		^ anObject foo' on: userClass.

	userPackage addExtensionImport: extensionOnObject.
	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new.

	self assert: (userInstance perform: #scopedUser: with: pointClass new) equals: 11.
	self assert: (userInstance perform: #scopedUser: with: objectClass new) equals: 10.
]

{ #category : 'tests - semantic' }
ExtensionTest >> test15ExtensionsInHierarchySubclassBindingFirst [

	| userInstance |
	self compile: 'foo ^ 10' on: extensionOnObject.
	self compile: 'foo ^ 42' on: extensionOnPoint.
	self compile: 'scopedUser: anObject
		^ anObject foo' on: userClass.

	userPackage addExtensionImport: extensionOnObject.
	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new.

	self assert: (userInstance perform: #scopedUser: with: pointClass new) equals: 42.
	self assert: (userInstance perform: #scopedUser: with: objectClass new) equals: 10.
]

{ #category : 'tests - semantic' }
ExtensionTest >> test15ExtensionsInHierarchySuperclassBindingFirst [

	| userInstance |
	self compile: 'foo ^ 10' on: extensionOnObject.
	self compile: 'foo ^ 42' on: extensionOnPoint.
	self compile: 'scopedUser: anObject
		^ anObject foo' on: userClass.

	userPackage addExtensionImport: extensionOnObject.
	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new.

	self assert: (userInstance perform: #scopedUser: with: objectClass new) equals: 10.
	self assert: (userInstance perform: #scopedUser: with: pointClass new) equals: 42.
]

{ #category : 'tests - semantic' }
ExtensionTest >> test15ExtensionsWithIsolatedSuperSends [

	| userInstance extensionOnPoint2 superSenderSelector pointObject |
	definerPackage2 := Package named: 'Definer2'.
	extensionOnPoint2 := self createExtensionNamed: #ExtensionOfPoint2 forBehavior: pointClass inPackage: definerPackage2.

	self compile: 'foo ^ 10' on: extensionOnObject.
	superSenderSelector := self compile: 'foo ^ super foo + 1' on: extensionOnPoint2.
	self
		compile: 'scopedUser: anObject
		^ anObject foo'
		on: userClass.

	userPackage addExtensionImport: extensionOnObject.
	userPackage addExtensionImport: extensionOnPoint2.
	userInstance := userClass new.

	self assert: (userInstance perform: #scopedUser: with: objectClass new) equals: 10.

	pointObject := pointClass new.
	self should: [ userInstance perform: #scopedUser: with: pointObject ] raise: MessageNotUnderstood with: [ :dnu |
			self assert: dnu receiver equals: pointObject.
			self assert: dnu message selector equals: (extensionOnPoint2 package visibleSelectorForSymbol: #foo). "I don't like the sender sender sender"
			self assert: dnu signalerContext sender sender sender method == (pointClass >> superSenderSelector) ]
]

{ #category : 'tests - runtime' }
ExtensionTest >> test15LookupAliasedSelectorInUserReturnsExtendedClass [

	| definerScopedSelector userScopedSelector extendedClass1 extendedClass2 |
	self compile: 'asString ^ ''youpiii''' on: extensionOnPoint.

	userPackage addExtensionImport: extensionOnPoint.

	definerScopedSelector := definerPackage visibleSelectorForSymbol: #asString.
	userScopedSelector := userPackage visibleSelectorForSymbol: #asString.
	extendedClass1 := userScopedSelector lookupAliasedMethodOnReceiverClass: Point.
	extendedClass2 := definerScopedSelector lookupAliasedMethodOnReceiverClass: Point.

	self assert: extendedClass1 == extendedClass2
]

{ #category : 'tests - runtime' }
ExtensionTest >> test16ExtensionDoesNotTrackAliasedClassBeforeSend [

	| userInstance scopedSelector |
	self compile: 'asString ^ ''youpiii''' on: extensionOnPoint.
	self
		compile: 'scopedUser: anObject
		^ anObject asString'
		on: userClass.

	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new.

	scopedSelector := userPackage visibleSelectorForSymbol: #asString.
	self deny: (scopedSelector extendedBehaviors includes: pointClass)
]

{ #category : 'tests - runtime' }
ExtensionTest >> test17ExtensionSelectorDoesNotDefineAlias [

	| userInstance definerScopedSelector |
	self compile: 'asString ^ ''this is not an extension''' on: objectClass.
	self compile: 'asString ^ ''youpiii''' on: extensionOnPoint.
	self
		compile: 'scopedUser: anObject
		^ anObject asString'
		on: userClass.

	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new. "This sends a scoped message to a non extended class.
	The lookup will find the global selector and alias it to the scoped one."
	self assert: (userInstance perform: #scopedUser: with: objectClass new) equals: 'this is not an extension'.

	definerScopedSelector := definerPackage visibleSelectorForSymbol: #asString.

	self assert: definerScopedSelector extendedBehaviors asArray equals: { pointClass }.
	self assert: definerScopedSelector aliasedBehaviors isEmpty
]

{ #category : 'tests - runtime' }
ExtensionTest >> test18CleanExtendedBehaviorsCleansExtensionMethods [

	| scopedSelector |
	scopedSelector := self compile: 'extensionMethod ^ 42' on: extensionOnObject.
	self assert: scopedSelector isScopedSelector.

	self assert: (objectClass new perform: scopedSelector) equals: 42.

	definerPackage cleanupExtendedBehaviors.

	self deny: (objectClass new respondsTo: scopedSelector)
]

{ #category : 'tests - runtime' }
ExtensionTest >> test18ScopedSelectorTracksAliasedClassAfterSend [

	| userInstance userScopedSelector |
	self compile: 'asString ^ ''this is not an extension''' on: objectClass.
	self compile: 'asString ^ ''youpiii''' on: extensionOnPoint.
	self
		compile: 'scopedUser: anObject
		^ anObject asString'
		on: userClass.

	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new. "This sends a scoped message to a non extended class.
	The lookup will find the global selector and alias it to the scoped one."
	self assert: (userInstance perform: #scopedUser: with: objectClass new) equals: 'this is not an extension'.

	userScopedSelector := userPackage visibleSelectorForSymbol: #asString.

	self assert: userScopedSelector extendedBehaviors isEmpty.
	self assertCollection: userScopedSelector aliasedBehaviors asArray hasSameElements: {
			objectClass.
			pointClass }
]

{ #category : 'tests - runtime' }
ExtensionTest >> test19CleanExtendedBehaviorsRemovesTrackedBehaviors [

	| receiver scopedSelector |
	self compile: 'extensionMethod ^ 42' on: extensionOnObject.
	self compile: 'userMethod ^ self extensionMethod' on: userClass.

	userPackage addExtensionImport: extensionOnObject.

	receiver := userClass new.
	receiver perform: #userMethod.

	scopedSelector := definerPackage visibleSelectorForSymbol: #extensionMethod.
	definerPackage cleanupExtendedBehaviors.

	self assert: scopedSelector extendedBehaviors isEmpty
]

{ #category : 'tests - runtime' }
ExtensionTest >> test20CleanExtendedBehaviorsCleansAliases [

	| userInstance scopedSelector |
	self compile: 'asString ^ ''this is not an extension''' on: objectClass.
	self compile: 'asString ^ ''youpiii''' on: extensionOnPoint.
	self
		compile: 'scopedUser: anObject
		^ anObject asString'
		on: userClass.

	userPackage addExtensionImport: extensionOnPoint.
	userInstance := userClass new.

	self assert: (userInstance perform: #scopedUser: with: objectClass new) equals: 'this is not an extension'.

	scopedSelector := userPackage visibleSelectorForSymbol: #asString.

	userPackage cleanupExtendedBehaviors.

	self deny: (scopedSelector extendedBehaviors includes: objectClass)
]

{ #category : 'tests - runtime' }
ExtensionTest >> test21ExtensionMethodCanNotAccessInstanceVariable [

	pointClass classInstaller
		update: pointClass
		to: [ :builder | 
			builder
				sourcesManager: NoSourcesManager new;
				slots: (pointClass localSlots copyWith: (InstanceVariableSlot named: #x)) ].

	self should: [ self compile: 'getX ^ x' on: extensionOnPoint ] raise: OCCompilationError
]

{ #category : 'tests - legacy extensions' }
ExtensionTest >> test22LegacyExtensionSeesExtensionsOfItsPackage [

	self compile: 'extension ^ 42' on: extensionOnPoint.
	self compile: 'legacy ^ self extension' on: pointClass extensionOf: definerPackage.

	self assert: (pointClass new perform: #legacy) equals: 42
]

{ #category : 'tests - legacy extensions' }
ExtensionTest >> test23LegacyExtensionSeesExtensionsOfItsPackageIfDefinedBackwards [

	self compile: 'legacy ^ self extension' on: pointClass extensionOf: definerPackage.
	self compile: 'extension ^ 42' on: extensionOnPoint.

	self assert: (pointClass new perform: #legacy) equals: 42
]

{ #category : 'tests - legacy extensions' }
ExtensionTest >> test24LegacyExtensionDoesNotSeeExtensionsOfThePackageOfItsClass [

	self compile: 'extension ^ 42' on: extensionOnPoint.
	userPackage addExtensionImport: extensionOnPoint.
	self compile: 'legacy ^ self extension' on: pointClass extensionOf: extendedPackage.

	self should: [ pointClass new perform: #legacy ] raise: MessageNotUnderstood
]

{ #category : 'tests - legacy extensions' }
ExtensionTest >> test25LegacyExtensionSeesExtensionsOfItsPackageAfterRecompilation [

	self compile: 'extension ^ 42' on: extensionOnPoint.
	self compile: 'legacy ^ self extension' on: pointClass extensionOf: definerPackage.

	(pointClass >> #legacy) recompile.

	self assert: (pointClass new perform: #legacy) equals: 42
]

{ #category : 'tests - legacy extensions' }
ExtensionTest >> test26LegacyExtensionSeesExtensionsOfItsPackageAfterCompilingWithoutProtocol [
	"Compiling an existing method without a protocol keeps the one it has"

	self compile: 'extension ^ 42' on: extensionOnPoint.
	self compile: 'legacy ^ 0' on: pointClass extensionOf: definerPackage.
	self compile: 'legacy ^ self extension' on: pointClass.

	self assert: (pointClass new perform: #legacy) equals: 42
]

{ #category : 'tests - legacy extensions' }
ExtensionTest >> test27LegacyExtensionSeesExtensionsOfItsPackageAfterRebuildingItsClass [
	"Changing the slots of a class recompiles its methods in a new class"

	self compile: 'extension ^ 42' on: extensionOnPoint.
	self compile: 'legacy ^ self extension' on: pointClass extensionOf: definerPackage.

	pointClass := pointClass addSlot: #x asSlot.

	self assert: ((pointClass >> #legacy) literals identityIncludes: (definerPackage visibleSelectorForSymbol: #extension))
]

{ #category : 'tests - legacy extensions' }
ExtensionTest >> test28ASTOfLegacyExtensionUsesTheScopedSelector [

	self compile: 'extension ^ 42' on: extensionOnPoint.
	self compile: 'legacy ^ self extension' on: pointClass extensionOf: definerPackage.

	self
		assert: (pointClass >> #legacy) parseTree sendNodes first selector
		identicalTo: (definerPackage visibleSelectorForSymbol: #extension)
]

{ #category : 'tests - legacy extensions' }
ExtensionTest >> test29FailingToCompileALegacyExtensionDoesNotCreateItsPackage [

	self should: [ self compile: 'legacy ^ ' on: pointClass extensionOf: (Package named: 'New') ] raise: OCCompilationError.

	self deny: (environment organization hasPackage: 'New')
]

{ #category : 'tests - migration' }
ExtensionTest >> test30CallerSeesMethodMigratedToAnExtensionOfItsPackage [

	self compile: 'callee ^ 42' on: pointClass extensionOf: definerPackage.
	self compile: 'caller ^ self callee' on: pointClass extensionOf: definerPackage.

	self compile: 'callee ^ 42' on: extensionOnPoint.
	pointClass removeSelector: #callee.

	self assert: (pointClass new perform: #caller) equals: 42
]

{ #category : 'tests - semantic' }
ExtensionTest >> test31StringEqualToTheSelectorIsKept [

	| selector |
	selector := self compile: 'foo ^ ''foo''' on: extensionOnObject.

	self assert: (objectClass new perform: selector) equals: 'foo'
]

{ #category : 'tests - semantic' }
ExtensionTest >> test32SymbolEqualToTheSelectorIsKept [

	| selector |
	selector := self compile: 'foo ^ #foo' on: extensionOnObject.

	self assert: (objectClass new perform: selector) == #foo
]

{ #category : 'tests - semantic' }
ExtensionTest >> test33SymbolIsKeptWhenTheMethodIsAlsoRecursive [

	| selector |
	selector := self compile: 'foo: n ^ n = 0 ifTrue: [ #foo: ] ifFalse: [ self foo: n - 1 ]' on: extensionOnObject.

	self assert: (objectClass new perform: selector with: 1) == #foo:
]

{ #category : 'tests - semantic' }
ExtensionTest >> test34RecursiveExtensionSeesItselfInABlock [

	| selector |
	selector := self compile: 'foo: n ^ n = 0 ifTrue: [ 42 ] ifFalse: [ (#( 1 ) collect: [ :each | self foo: n - each ]) first ]' on: extensionOnObject.

	self assert: (objectClass new perform: selector with: 1) equals: 42
]

{ #category : 'tests - runtime' }
ExtensionTest >> test35InstallingAnExtensionRecompilesOnlyItsSenders [

	| senderSelector otherSelector sender other |
	senderSelector := self compile: 'sender ^ self foo' on: extensionOnObject.
	otherSelector := self compile: 'other ^ 1' on: extensionOnObject.
	sender := objectClass methodDict at: senderSelector.
	other := objectClass methodDict at: otherSelector.

	self compile: 'foo ^ 42' on: extensionOnObject.

	self deny: (objectClass methodDict at: senderSelector) == sender.
	self assert: (objectClass methodDict at: otherSelector) == other
]

{ #category : 'tests - semantic' }
ExtensionTest >> test36RecompilingALegacyExtensionKeepsTheNewOne [

	| selector |
	"Both classes have the extension foo"
	selector := self compile: 'foo ^ ''object''' on: extensionOnObject.
	pointClass compile: 'foo ^ ''point''' classified: '*Definer' withStamp: DateAndTime now logSource: false.
	self compile: 'foo ^ ''point''' on: extensionOnPoint.
	self assert: (pointClass new perform: selector) equals: 'point'.

	"The migration recompiles the legacy method, then removes it"
	pointClass compile: 'foo ^ ''point''' classified: '*Definer' withStamp: DateAndTime now logSource: false.
	pointClass removeSelector: #foo.

	self assert: (pointClass new perform: selector) equals: 'point'
]

{ #category : 'tests - semantic' }
ExtensionTest >> test37AliasFollowsTheRecompiledMethod [

	| selector |
	selector := self compile: 'foo ^ ''object''' on: extensionOnObject.
	self compile: 'foo ^ 1' on: pointClass.
	self assert: (pointClass new perform: selector) equals: 1.

	self compile: 'foo ^ 2' on: pointClass.

	self assert: (pointClass new perform: selector) equals: 2
]

{ #category : 'tests - runtime' }
ExtensionTest >> test38RecordSelectorConvertsScopedSelectorToSymbol [

	| scopedSelector |
	scopedSelector := definerPackage defineScopedSelector: #scopedSelectorRecordTest.

	Symbol recordSelector: scopedSelector.
	self deny: (Symbol selectorTable includes: scopedSelector).
	self assert: (Symbol selectorTable includes: #scopedSelectorRecordTest)
]

{ #category : 'tests - runtime' }
ExtensionTest >> test39RebuildSelectorTableContainsOnlySymbols [

	| navigation table scopedSelector |
	self compile: 'extensionMethod ^ 42' on: extensionOnObject.
	scopedSelector := extensionOnObject localSelectors anyOne.
	self deny: scopedSelector isSymbol.

	navigation := SystemNavigation new
		              environment: environment;
		              yourself.
	table := Symbol rebuildSelectorTableFrom: navigation.
	self deny: (table includes: scopedSelector).
	self assert: (table includes: #extensionMethod).
	self assert: (table allSatisfy: [ :each | each isSymbol ])
]
