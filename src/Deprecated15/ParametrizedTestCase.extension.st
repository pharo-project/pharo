Extension { #name : 'ParametrizedTestCase' }

{ #category : '*Deprecated15' }
ParametrizedTestCase >> parametersToUse: aCollection [
	"I do not know which case of the matrix I am, so I am the only one"

	self deprecated: 'Use suiteForSelector: of my class, which gives the parameters to every case' in: #Pharo15.
	self parametersToUse: aCollection caseIndex: 1 of: 1
]
