Class {
	#name : 'UndefinedPackageTest',
	#superclass : 'PackageTestCase',
	#category : 'Kernel-CodeModel-Tests-Packages',
	#package : 'Kernel-CodeModel-Tests',
	#tag : 'Packages'
}

{ #category : 'tests' }
UndefinedPackageTest >> testCannotRemoveUndefinedPackage [

	| undefinedPackage |
	undefinedPackage := self undefinedPackage.

	undefinedPackage removeFromSystem.

	self assert: self undefinedPackage isNotNil.
	self assert: self undefinedPackage identicalTo: undefinedPackage
]

{ #category : 'tests' }
UndefinedPackageTest >> testDefineClassInUndefinedPackageAddsClass [

	| class announcements |
	announcements := OrderedCollection new.
	testEnvironment codeChangeAnnouncer
		when: ClassAdded
		do: [ :ann | announcements add: ann ]
		for: self.

	class := self class classInstaller make: [ :aClassBuilder |
		aClassBuilder
			name: #MyUndefinedPackageTestClass;
			package: UndefinedPackage undefinedPackageName;
			installingEnvironment: testEnvironment ].

	self assert: self undefinedPackage organizer identicalTo: self organizer.
	self assert: self undefinedPackage environment identicalTo: testEnvironment.
	self assert: (self undefinedPackage definedClasses includes: class).
	self assert: (self undefinedPackage undefinedTag includesClass: class).
	self assert: (announcements anySatisfy: [ :ann | ann classAdded == class ]).

	self undefinedPackage removeClass: class.

	self deny: (self undefinedPackage definedClasses includes: class).
	self assert: (self undefinedPackage tags includes: self undefinedPackage undefinedTag)
]

{ #category : 'tests' }
UndefinedPackageTest >> testDefineClassInUndefinedPackageAfterRemovingEmptyTagsAndRepackage [

	| class addedAnnouncements repackagedAnnouncements targetPackage |
	addedAnnouncements := OrderedCollection new.
	repackagedAnnouncements := OrderedCollection new.
	testEnvironment codeChangeAnnouncer
		when: ClassAdded
		do: [ :ann | addedAnnouncements add: ann ]
		for: self.
	testEnvironment codeChangeAnnouncer
		when: ClassRepackaged
		do: [ :ann | repackagedAnnouncements add: ann ]
		for: self.

	self organizer removeEmptyPackagesAndTags.
	self assert: (self undefinedPackage tags includes: self undefinedPackage undefinedTag).

	class := self class classInstaller make: [ :aClassBuilder |
		aClassBuilder
			name: #MyUndefinedPackageRepackageTestClass;
			package: UndefinedPackage undefinedPackageName;
			installingEnvironment: testEnvironment ].

	self assert: (self undefinedPackage definedClasses includes: class).
	self assert: addedAnnouncements size equals: 1.
	self assert: repackagedAnnouncements isEmpty.

	targetPackage := self ensurePackage: #TargetPackageForUndefinedTest.
	targetPackage moveClass: class toTag: targetPackage name.

	self deny: (self undefinedPackage definedClasses includes: class).
	self assert: (targetPackage definedClasses includes: class).
	self assert: addedAnnouncements size equals: 1.
	self assert: repackagedAnnouncements size equals: 1
]

{ #category : 'tests' }
UndefinedPackageTest >> testIsUndefined [

	self assert: self undefinedPackage isUndefined.

	self deny: (self ensurePackage: #Package1) isUndefined
]

{ #category : 'tests' }
UndefinedPackageTest >> testName [

	self assert: self undefinedPackage name equals: UndefinedPackage undefinedPackageName
]

{ #category : 'tests' }
UndefinedPackageTest >> testPackageOfUnpackagedClass [

	| class |
	class := self class classInstaller make: [ :aClassBuilder |
		         aClassBuilder
			         name: #MyTestClass;
			         installingEnvironment: testEnvironment ].

	self assert: class package identicalTo: self undefinedPackage
]

{ #category : 'tests' }
UndefinedPackageTest >> testTagOf [

	self assert: (self undefinedPackage tagOf: self class) equals: self undefinedPackage undefinedTag.
	self assert: (self undefinedPackage tagOf: self class) name equals: UndefinedPackageTag undefinedPackageTagName
]

{ #category : 'tests' }
UndefinedPackageTest >> undefinedPackage [

	^ self organizer undefinedPackage
]
