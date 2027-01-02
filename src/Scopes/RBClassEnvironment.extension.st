Extension { #name : 'RBClassEnvironment' }

{ #category : '*Scopes' }
RBClassEnvironment >> addPackage: aPackage [
	^ self
]

{ #category : '*Scopes' }
RBClassEnvironment >> definedClassesDo: aBlock [ 
	^ self classesDo: aBlock
]

{ #category : '*Scopes' }
RBClassEnvironment >> fullPackages [
	^ Set new
]
