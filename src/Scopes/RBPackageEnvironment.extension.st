Extension { #name : 'RBPackageEnvironment' }

{ #category : '*Scopes' }
RBPackageEnvironment >> addClass: aClass [
	^ self
]

{ #category : '*Scopes' }
RBPackageEnvironment >> definedClassesDo: aBlock [ 
	| enumerated enumerator |
	enumerated := IdentitySet new.
	enumerator := [ :each |
		(enumerated includes: each) ifFalse: [
			(environment includesClass: each)
				ifTrue: [ aBlock value: each ].
			(environment includesClass: each classSide)
				ifTrue: [ aBlock value: each classSide].
			enumerated add: each ] ].
	packages do: [ :package |
		package definedClasses do: enumerator ]
]

{ #category : '*Scopes' }
RBPackageEnvironment >> isPackageEnvironment [
	^ true
]

{ #category : '*Scopes' }
RBPackageEnvironment >> orphanClasses [
	^ Set new
]

{ #category : '*Scopes' }
RBPackageEnvironment >> removeClass: aClass [
	^ self
]
