Class {
	#name : 'RenrakuTest',
	#superclass : 'ReCodeBasedTestCase',
	#category : 'Renraku-Tests-Rules',
	#package : 'Renraku-Tests',
	#tag : 'Rules'
}

{ #category : 'tests' }
RenrakuTest >> testBan [
	| criticToSkip |

	criticToSkip := testClass critiques detect: [ :critic |
		critic rule class = ScreamerRule ].

	testClass ban: criticToSkip.

	self assert: (testClass critiques noneSatisfy: [ :critic |
		critic rule class = ScreamerRule ])
]

{ #category : 'tests' }
RenrakuTest >> testBan1 [
	| criticToSkip |


	criticToSkip := testMethod critiques detect: [ :critic |
		critic rule class = ScreamerRule ].

	testMethod ban: criticToSkip.

	self assert: (testMethod critiques noneSatisfy: [ :critic |
		critic rule class = ScreamerRule ])
]

{ #category : 'tests' }
RenrakuTest >> testBan2 [
	| criticToSkip |


	criticToSkip := testMethod critiques detect: [ :critic |
		critic rule class = ScreamerRule ].

	testClass ban: criticToSkip.

	self assert: (testMethod critiques noneSatisfy: [ :critic |
		critic rule class = ScreamerRule ])
]

{ #category : 'tests' }
RenrakuTest >> testBanForPackage [
	| criticToSkip |

	criticToSkip := testClass critiques detect: [ :critic |
		critic rule class = ScreamerRule ].

	testPackage ban: criticToSkip.

	self assert: (testClass2 critiques noneSatisfy: [ :critic |
		critic rule class = ScreamerRule ])
]

{ #category : 'tests' }
RenrakuTest >> testRejectedRuleForPackage [

	testPackage packageManifest class compile: 'rejectRules ^ #(' , ScreamerRule name , ')'.

	ReRuleManager reset.

	self assert: (testClass critiques noneSatisfy: [ :critic | critic rule class = ScreamerRule ]).
	self assert: (testMethod critiques noneSatisfy: [ :critic | critic rule class = ScreamerRule ])
]
