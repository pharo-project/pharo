Extension { #name : 'RBCompositeEnvironment' }

{ #category : '*Scopes' }
RBCompositeEnvironment >> addClass: aClass [

	self classEnvironment addClass: aClass
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> addPackage: aPackage [

	self environment addPackage: aPackage.
	self otherEnvironment addPackage: aPackage
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> classEnvironment [
	^ environment
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> classesInHierarchies [
	self shouldBeImplemented.
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> definedClassesDo: aBlock [
	| enumerated |
	enumerated := IdentitySet new.
	self classEnvironment definedClassesDo: [ :each |
		aBlock value: each.
		enumerated add: each].
	self packageEnvironment definedClassesDo: [ :each |
		(enumerated includes: each)
			ifFalse: [ aBlock value: each ] ]
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> definesPackageNamed: aPackageName [

	^ (self packages collect: [ :p | p name ]) includes:
		  aPackageName
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> fullPackages [
	" full packages are packages explicitely defined in the scope. i.e. there is a RBPackageEnvironment defining them "
	self subclassResponsibility 
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> isTerminal [

	^ (environment isClassEnvironment or: [
		   environment isPackageEnvironment ]) and: [
		  otherEnvironment isClassEnvironment or: [
			  otherEnvironment isPackageEnvironment ] ]
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> orphanClasses [
	"orphan classes are those whose package is not among the scope full packages"
	
	| theClasses packagesCache fullPackages |
	
	fullPackages := self fullPackages.
	"orphan classes do not include extended classes from the package"
	theClasses := self rawOrphanClasses reject: [ :each | each isMeta ].
	packagesCache := Dictionary new.
	theClasses do: [ :each | packagesCache at: each put: each package ].
	^ theClasses reject: [ :class |
		  fullPackages includes: (packagesCache at: class) ]
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> packageEnvironment [
	^ otherEnvironment
]

{ #category : '*Scopes' }
RBCompositeEnvironment >> rawOrphanClasses [
	self subclassResponsibility 
]
