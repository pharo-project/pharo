Extension { #name : 'TestCase' }

{ #category : '*Deprecated15' }
TestCase class >> history: aDictionary [
	"Reset the history first, because a parametrized test class also remembers the status of each case"

	self deprecated: 'Use recordStatus:of:, forgetStatusOf: or resetHistory' in: #Pharo15.
	self resetHistory.
	history := aDictionary.
	self historyAnnouncer announce: (TestSuiteEnded result: self)
]
