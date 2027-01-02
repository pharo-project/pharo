Extension { #name : 'RBBrowserEnvironment' }

{ #category : '*Scopes' }
RBBrowserEnvironment >> fullPackages [
	^ self packages
]

{ #category : '*Scopes' }
RBBrowserEnvironment >> isPackageEnvironment [
	
	^ false
]

{ #category : '*Scopes' }
RBBrowserEnvironment >> orphanClasses [
	^ #()
]
