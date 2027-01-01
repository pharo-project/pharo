"
SUnit tests for byte symbols
"
Class {
	#name : 'ByteSymbolTest',
	#superclass : 'SymbolTest',
	#category : 'Collections-Strings-Tests-Base',
	#package : 'Collections-Strings-Tests',
	#tag : 'Base'
}

{ #category : 'coverage' }
ByteSymbolTest >> classToBeTested [

	^ ByteSymbol
]

{ #category : 'tests - creation' }
ByteSymbolTest >> testAs [
	| tStr symbol secondSymbol |
	tStr := DateAndTime now asString.
	symbol := tStr as: ByteSymbol.
	self assert: (Symbol allSymbols select: [ :e | e asString = tStr ]) size equals: 1.
	self assert: (ByteSymbol allInstances select: [ :e | e asString = tStr ]) size equals: 1.
	self assert: (ByteSymbol allInstances select: [ :e | e asString = tStr ]) equals: (Symbol allSymbols select: [ :e | e asString = tStr ]).
	secondSymbol := tStr as: ByteSymbol.
	self assert: (Symbol allSymbols select: [ :e | e asString = tStr ]) size equals: 1.
	self assert: (ByteSymbol allInstances select: [ :e | e asString = tStr ]) size equals: 1.
	self assert: secondSymbol identicalTo: symbol
]

{ #category : 'tests - non-creation' }
ByteSymbolTest >> testNew [

	self should: [ByteSymbol new: 5 ] raise: self defaultTestError
]

{ #category : 'tests - creation' }
ByteSymbolTest >> testNewFrom [
	| dt symbol secondSymbol |
	dt := DateAndTime now asString.
	symbol := ByteSymbol newFrom: dt.
	self assert: (Symbol allSymbols select: [ :e | e asString = dt ]) size equals: 1.
	self assert: (ByteSymbol allInstances select: [ :e | e = dt ]) size equals: 1.
	self assert: (Symbol allSymbols select: [ :e | e asString = dt ]) equals: (ByteSymbol allInstances select: [ :e | e = dt ]).
	secondSymbol := ByteSymbol newFrom: dt.
	self assert: (Symbol allSymbols select: [ :e | e asString = dt ]) size equals: 1.
	self assert: (ByteSymbol allInstances select: [ :e | e = dt ]) size equals: 1.
	self assert: secondSymbol identicalTo: symbol
]

{ #category : 'tests - creation' }
ByteSymbolTest >> testReadFromString [
	| str strWithPound symbol secondSymbol |
	Smalltalk garbageCollect.
	str := 'notYetExisting'.
	self assert: (Symbol allSymbols select: [ :e | e asString = str ]) size equals: 0.
	self assert: (ByteSymbol allInstances select: [ :e | e asString = str ]) size equals: 0.
	strWithPound := '#' , str.
	symbol := ByteSymbol readFromString: strWithPound.
	self assert: (Symbol allSymbols select: [ :e | e asString = str ]) size equals: 1.
	self assert: (ByteSymbol allInstances select: [ :e | e = str ]) size equals: 1.
	self assert: (Symbol allSymbols select: [ :e | e asString = str ]) equals: (ByteSymbol allInstances select: [ :e | e = str ]).
	secondSymbol := ByteSymbol readFromString: strWithPound.
	self assert: (Symbol allSymbols select: [ :e | e asString = str ]) size equals: 1.
	self assert: (ByteSymbol allInstances select: [ :e | e = str ]) size equals: 1.
	self assert: secondSymbol identicalTo: symbol
]
