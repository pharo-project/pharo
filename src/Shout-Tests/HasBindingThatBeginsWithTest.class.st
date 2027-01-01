"
I test hasBindingThatBeginsWith:, which Shout adds to classes, dictionaries and scopes.
My variables are only there to be found by the tests.
"
Class {
	#name : 'HasBindingThatBeginsWithTest',
	#superclass : 'TestCase',
	#instVars : [
		'ivarForTesting'
	],
	#classVars : [
		'MyClassVarForTesting'
	],
	#category : 'Shout-Tests',
	#package : 'Shout-Tests'
}

{ #category : 'accessing' }
HasBindingThatBeginsWithTest class >> myClassVarForTesting [

	^MyClassVarForTesting
]

{ #category : 'accessing' }
HasBindingThatBeginsWithTest >> ivarForTesting [

	^ ivarForTesting
]

{ #category : 'tests' }
HasBindingThatBeginsWithTest >> testClass [

	"Lookup in slots of the current class.
	This class defines #ivarForTesting"
	self assert: (self class hasBindingThatBeginsWith: 'ivarFo').

	"Pools are looked up, too"
	self assert: (PoolDefiner hasBindingThatBeginsWith: 'AnAu').
	self assert: (RootClassPoolUser hasBindingThatBeginsWith: 'AnAu').

	"Lookup in globals too"
	self assert: (self class hasBindingThatBeginsWith: 'Object')
]

{ #category : 'tests' }
HasBindingThatBeginsWithTest >> testDictionaries [

	{ Dictionary. IdentityDictionary. PluggableDictionary. SmallDictionary. SmallIdentityDictionary. WeakKeyDictionary. WeakIdentityKeyDictionary. WeakValueDictionary. WeakIdentityValueDictionary. SystemEnvironment }
		do: [ :each |
			| newDict |
			newDict := each new
				at: #abc put: 10;
				at: #abcd put: 100;
				at: #def put: 20;
				yourself.
			self assert: (newDict hasBindingThatBeginsWith: 'ab').
			self assert: (newDict hasBindingThatBeginsWith: 'def').
			self deny: (newDict hasBindingThatBeginsWith: 'defg') ]
]

{ #category : 'tests' }
HasBindingThatBeginsWithTest >> testMetaclass [
	self assert: (SmalltalkImage class hasBindingThatBeginsWith: 'Compiler').
	self assert: (SmalltalkImage class hasBindingThatBeginsWith: 'Object').

	"Pools are looked up, too"
	self assert: (PoolDefiner class hasBindingThatBeginsWith: 'AnAu')
]

{ #category : 'tests' }
HasBindingThatBeginsWithTest >> testScopeWithClassVar [
	self assert: (thisContext astScope hasBindingThatBeginsWith: 'MyClass').
	self deny: (thisContext astScope hasBindingThatBeginsWith: 'NonExMYCL')
]

{ #category : 'tests' }
HasBindingThatBeginsWithTest >> testScopeWithGlobal [
	self assert: (thisContext astScope hasBindingThatBeginsWith: 'Obj').
	self deny: (thisContext astScope hasBindingThatBeginsWith: 'OBj')
]

{ #category : 'tests' }
HasBindingThatBeginsWithTest >> testScopeWithSlot [
	self assert: (thisContext astScope hasBindingThatBeginsWith: 'ivarFo').
	self deny: (thisContext astScope hasBindingThatBeginsWith: 'ivarForDoesNotExist').

	"super and self, too"
	self assert: (thisContext astScope hasBindingThatBeginsWith: 'sel').
	self assert: (thisContext astScope hasBindingThatBeginsWith: 'sup')
]

{ #category : 'tests' }
HasBindingThatBeginsWithTest >> testScopeWithTemp [
	| tempForTesting |
	tempForTesting := 'only',  'forTest'.
	self assert: (thisContext astScope hasBindingThatBeginsWith: 'tempFor').
	self deny: (thisContext astScope hasBindingThatBeginsWith: 'TempForTest').

	"thisContext is known, too"
	self assert: (thisContext astScope hasBindingThatBeginsWith: 'thisC').
	^tempForTesting
]

{ #category : 'tests' }
HasBindingThatBeginsWithTest >> testSystemEnvironment [

	self assert: (Smalltalk globals hasBindingThatBeginsWith: 'Obje').
	self deny: (Smalltalk globals hasBindingThatBeginsWith: 'NOTHEREIope')
]
