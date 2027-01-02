Extension { #name : 'RBBrowserEnvironmentWrapper' }

{ #category : '*Scopes' }
RBBrowserEnvironmentWrapper >> isNotEmpty [
	^ self isEmpty not
]

{ #category : '*Scopes' }
RBBrowserEnvironmentWrapper >> packagesDo: aBlock [

	self packages do: [ :each | aBlock value: each ]
]

{ #category : '*Scopes' }
RBBrowserEnvironmentWrapper >> systemScope [
	^ self
]
