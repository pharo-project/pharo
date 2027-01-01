"
SUnit tests for OrderedIdentityDictionary
"
Class {
	#name : 'OrderedIdentityDictionaryTest',
	#superclass : 'OrderedDictionaryTest',
	#category : 'Collections-Sequenceable-Tests-Ordered',
	#package : 'Collections-Sequenceable-Tests',
	#tag : 'Ordered'
}

{ #category : 'accessing' }
OrderedIdentityDictionaryTest >> dictionaryClass [
	^ OrderedIdentityDictionary
]

{ #category : 'testing' }
OrderedIdentityDictionaryTest >> isTestingIdentityDictionary [
	^ true
]

{ #category : 'tests' }
OrderedIdentityDictionaryTest >> testEqualsComparesKeysByIdentity [
	"The keys are equal but not identical, so the order of the two is different"
	| keyOne keyTwo dictionaryOne dictionaryTwo |

	keyOne := 'key' copy.
	keyTwo := 'key' copy.
	dictionaryOne := self dictionaryClass newFrom: { (keyOne -> 1). (keyTwo -> 1) }.
	dictionaryTwo := self dictionaryClass newFrom: { (keyTwo -> 1). (keyOne -> 1) }.
	self assertDictionary: dictionaryOne doesNotEqual: dictionaryTwo.

	dictionaryTwo := self dictionaryClass newFrom: { (keyOne -> 1). (keyTwo -> 1) }.
	self assertDictionary: dictionaryOne equals: dictionaryTwo
]
