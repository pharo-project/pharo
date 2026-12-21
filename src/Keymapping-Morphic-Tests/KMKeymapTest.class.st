"
SUnit tests for the key map
"
Class {
	#name : 'KMKeymapTest',
	#superclass : 'AbstractKeymappingTest',
	#category : 'Keymapping-Morphic-Tests',
	#package : 'Keymapping-Morphic-Tests'
}

{ #category : 'tests' }
KMKeymapTest >> keymapContainer [
	^ KMRepository default
]

{ #category : 'tests' }
KMKeymapTest >> testExecute [
	| bm flag category |
	category := KMCategory named: #TestFoo.
	KMRepository default addCategory: category.
	bm := Morph new.
	bm attachKeymapCategory: #TestFoo.
	flag := false.
	category
		addKeymapEntry:
			(KMKeymap named: #Foo shortcut: $a asKeyCombination , $b asKeyCombination , $c asKeyCombination action: [ flag := true ]).
	category addKeymapEntry: (KMKeymap named: #Bar shortcut: $p asKeyCombination , $p asKeyCombination action: [  ]).
	{(self eventKey: $a).
	(self eventKey: $b).
	(self eventKey: $c)} do: [ :e | bm dispatchKeystrokeForEvent: e ].
	self assert: flag
]

{ #category : 'tests' }
KMKeymapTest >> testMatching [
	| category blockAction a b c p|

	a := self eventKey: $a.
	b := self eventKey: $b.
	c := self eventKey: $c.
	p := self eventKey: $p.

	blockAction := [self error: 'error'].

	category := KMCategory named: #testCategory.
	category addKeymapEntry:  (KMKeymap named: #Foo shortcut: $a asKeyCombination, $b asKeyCombination, $c asKeyCombination action: blockAction).
	category addKeymapEntry:  (KMKeymap named: #Fum shortcut: $p asKeyCombination, $p asKeyCombination action: blockAction).

	self assert: (category matches: {a}).
	self deny: (category matches: {b}).
	self assert: (category matches: {a. b}).
	self assert: (category matchesCompletely: {a. b. c}).
	self assert: (category matches: {p}).
	self assert: (category matchesCompletely: {p. p.}).
	self deny: (category matches: {a. p. p}).
	self deny: (category matches: {self eventKey: $l. self eventKey: $m. self eventKey: $n. self eventKey: $o})
]


{ #category : 'tests' }
KMKeymapTest >> testKeymapDescription [

	self
		assert: ($k meta named: #foo do: [ ] withDescription: 'Kill') description
		equals: 'Kill'
]

{ #category : 'tests' }
KMKeymapTest >> testKeymapWithoutDescriptionHasEmptyDescription [

	self
		assert: ($k meta named: #foo do: [ ] withDescription: nil) description
		equals: ''
]