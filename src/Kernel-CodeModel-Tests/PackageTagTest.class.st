"
SUnit tests for Package tags
"
Class {
	#name : 'PackageTagTest',
	#superclass : 'PackageTestCase',
	#category : 'Kernel-CodeModel-Tests-Packages',
	#package : 'Kernel-CodeModel-Tests',
	#tag : 'Packages'
}

{ #category : 'tests' }
PackageTagTest >> testAddClass [

	| xPackage yPackage yTag class |
	xPackage := self ensureXPackage.
	class := self newClassNamed: #NewClass in: xPackage tag: #TAG.

	self assert: (xPackage includesClass: class).
	self assert: (xPackage hasTag: #TAG).
	self assert: ((xPackage tagNamed: #TAG) includesClass: class).

	yPackage := self ensureYPackage.
	yTag := yPackage ensureTag: #YTag.
	yTag addClass: class.

	self deny: (xPackage includesClass: class).
	self assert: (yPackage includesClass: class).
	self assert: (yTag includesClass: class).
	self assert: class package equals: yPackage.
	self assert: class packageTag equals: yTag.
	self assert: class packageTag package equals: yPackage
]

{ #category : 'tests' }
PackageTagTest >> testAddClassSettingPackageTag [

	| xPackage yPackage yTag class |
	xPackage := self ensureXPackage.
	class := self newClassNamed: #NewClass in: xPackage tag: #TAG.

	self assert: (xPackage includesClass: class).
	self assert: (xPackage hasTag: #TAG).
	self assert: ((xPackage tagNamed: #TAG) includesClass: class).

	yPackage := self ensureYPackage.
	yTag := yPackage ensureTag: #YTag.
	class packageTag: yTag.

	self deny: (xPackage includesClass: class).
	self assert: (yPackage includesClass: class).
	self assert: (yTag includesClass: class).
	self assert: class package equals: yPackage.
	self assert: class packageTag equals: yTag.
	self assert: class packageTag package equals: yPackage
]

{ #category : 'tests' }
PackageTagTest >> testAddClassTagWithEmptyName [

	| class |
	class := self newClassNamed: #NewClass in: self xPackageName.

	"When providing an empty tag name we expect to classify the class in the unclassify tag."
	class packageTag: ''.

	self assert: class packageTag isRoot.
	self deny: class packageTag name equals: ''
]

{ #category : 'tests' }
PackageTagTest >> testAddTrait [

	| xPackage yPackage yTag class |
	xPackage := self ensureXPackage.
	class := self newTraitNamed: #NewClass in: xPackage tag: #TAG.

	self assert: (xPackage includesClass: class).
	self assert: (xPackage hasTag: #TAG).
	self assert: ((xPackage tagNamed: #TAG) includesClass: class).

	yPackage := self ensureYPackage.
	yTag := yPackage ensureTag: #YTag.
	yTag addClass: class.

	self deny: (xPackage includesClass: class).
	self assert: (yPackage includesClass: class).
	self assert: (yTag includesClass: class).
	self assert: class package equals: yPackage.
	self assert: class packageTag equals: yTag.
	self assert: class packageTag package equals: yPackage
]

{ #category : 'tests' }
PackageTagTest >> testAddTraitSettingPackageTag [

	| xPackage yPackage yTag class |
	xPackage := self ensureXPackage.
	class := self newTraitNamed: #NewClass in: xPackage tag: #TAG.

	self assert: (xPackage includesClass: class).
	self assert: (xPackage hasTag: #TAG).
	self assert: ((xPackage tagNamed: #TAG) includesClass: class).

	yPackage := self ensureYPackage.
	yTag := yPackage ensureTag: #YTag.
	class packageTag: yTag.

	self deny: (xPackage includesClass: class).
	self assert: (yPackage includesClass: class).
	self assert: (yTag includesClass: class).
	self assert: class package equals: yPackage.
	self assert: class packageTag equals: yTag.
	self assert: class packageTag package equals: yPackage
]

{ #category : 'tests' }
PackageTagTest >> testCanHaveTagOfTheSameNameAsThePackage [

	| xPackage xTag |
	xPackage := self ensureXPackage.
	xTag := xPackage ensureTag: xPackage name.

	self assert: xTag package identicalTo: xPackage.
	self deny: xTag isRoot
]

{ #category : 'tests' }
PackageTagTest >> testIncludesClass [

	| package class tag |
	package := self ensurePackage: #Test1.
	class := self newClassNamed: 'TestClass' in: package tag: 'TAG'.
	tag := class packageTag.

	self assert: (package includesClass: class).
	self assert: (package hasTag: tag).
	self assert: tag name equals: 'TAG'.

	self assert: (tag includesClass: class).
	self assert: (tag includesClass: class class). "We want it to work with class side too"
	self deny: (tag includesClass: self class)
]

{ #category : 'tests' }
PackageTagTest >> testPromoteAsPackage [

	| package1 package2 class tag1 |
	package1 := self ensurePackage: #Test1.
	class := self newClassNamed: 'TestClass' in: package1 tag: 'TAG1'.
	class compile: 'foo ^42' classified: 'accessing'.

	tag1 := package1 tagNamed: 'TAG1'.

	tag1 promoteAsPackage.

	package2 := self organizer packageNamed: 'Test1-TAG1'.
	self assert: package2 isNotNil.
	self assert: (package2 classes includes: class).
	self deny: (package1 classes includes: class)
]

{ #category : 'tests' }
PackageTagTest >> testPromoteAsPackageMovesAllClassesWithHashCollision [

	| package1 package2 tag1 class1 class2 index |
	package1 := self ensurePackage: #Test1.
	class1 := self newClassNamed: 'TestClass1' in: package1 tag: 'TAG1'.
	tag1 := package1 tagNamed: 'TAG1'.

	"Create a second class whose identityHash collides with class1 in tag1's IdentitySet (initial capacity 5) so removing class1 during iteration shifts class2 into an already-visited slot."
	index := 2.
	[
		class2 := self newClassNamed: 'TestClass' , index asString in: package1 tag: 'OTHER'.
		(class2 identityHash \\ 5) = (class1 identityHash \\ 5) ] whileFalse: [
		class2 removeFromSystem.
		index := index + 1 ].
	package1 moveClass: class2 toTag: tag1.

	tag1 promoteAsPackage.

	package2 := self organizer packageNamed: 'Test1-TAG1'.
	self assert: package2 isNotNil.
	self assert: (package2 includesClass: class1).
	self assert: (package2 includesClass: class2).
	self assertEmpty: tag1 classes.
	self deny: (package1 hasTag: tag1)
]

{ #category : 'tests' }
PackageTagTest >> testRemoveClass [

	| package tag class |
	package := self ensurePackage: #Test1.
	tag := package ensureTag: #TAG.
	class := self newClassNamed: 'TestClass' in: package tag: 'TAG'.

	self assert: (tag includesClass: class).

	tag removeClass: class.

	self deny: (tag includesClass: class).
	self deny: (package includesClass: class).
	
	"We want the class to keep it's tag after been removed so that tools can act on it."
	self assert: class packageTag equals: tag
]

{ #category : 'tests' }
PackageTagTest >> testRemoveClassRemoveTagIfEmpty [

	| package tag class |
	package := self ensurePackage: #Test1.
	tag := package ensureTag: #TAG.
	class := self newClassNamed: 'TestClass' in: package tag: 'TAG'.

	self assert: (tag includesClass: class).
	self assert: (package hasTag: tag).

	tag removeClass: class.

	self deny: (tag includesClass: class).
	self deny: (package hasTag: tag)
]
