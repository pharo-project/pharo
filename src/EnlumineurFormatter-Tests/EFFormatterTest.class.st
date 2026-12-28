Class {
	#name : 'EFFormatterTest',
	#superclass : 'EFTest',
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'tests' }
EFFormatterTest >> format: aProgram [

	^ EFFormatter format: (OCParser parseExpression: aProgram)
]

{ #category : 'configurations' }
EFFormatterTest >> narrowLineConfiguration [

	^ self contextClass new
		  maxLineLength: 60;
		  yourself
]

{ #category : 'tests' }
EFFormatterTest >> testFormattingABlockWithAnInlineCodeKeepItInAsingleLine [

	self assert: (self format: 'emptyBlock:=[1 halt]') equals: 'emptyBlock := [ 1 halt ]'
]

{ #category : 'tests' }
EFFormatterTest >> testFormattingABlockWithSeveralLinesInsertAnIdentationIntheCurrentLayout [

	| source |
	source := 'block := [logger logAnalysisStart.
               self initialTestRun.
               self startBudget]'.

	self assert: (self format: source) equals:
'block := [
	         logger logAnalysisStart.
	         self initialTestRun.
	         self startBudget ]'
]

{ #category : 'tests' }
EFFormatterTest >> testFormattingABlockWithSeveralLinesInsertAnIdentationIntheCurrentLayoutAndDeleteItAfter [

	| source |
	source := '[
	               line a.
	               line bb.
	               line c.
	               [
		               line d.
		               line e ].
	               [
		               line f.
		               line g.
		               line h ] ]'.

	self assert: (self format: source) equals:
'[
	line a.
	line bb.
	line c.
	[
		line d.
		line e ].
	[
		line f.
		line g.
		line h ] ]'
]

{ #category : 'tests' }
EFFormatterTest >> testFormattingAnEmptyBlockKeepItWithoutlayoutTabs [

	self
		assert: (self format: 'emptyBlock := []')
		equals: 'emptyBlock := [ ]'
]

{ #category : 'tests - line wrapping' }
EFFormatterTest >> testLongAssignedBinaryMessageStaysAlignedWithItsValue [

	configurationSelector := #narrowLineConfiguration.
	self
		assertBody: 'x := self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz'
		isFormattedAs: 'x := self abcdefghijklmnopqrstuvwxyz
	     , self abcdefghijklmnopqrstuvwxyz
	     , self abcdefghijklmnopqrstuvwxyz'
]

{ #category : 'tests - line wrapping' }
EFFormatterTest >> testLongBinaryArgumentContinuesOnTheSameLevel [

	configurationSelector := #narrowLineConfiguration.
	self
		assertBody: 'self foo: self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz'
		isFormattedAs: 'self foo: self abcdefghijklmnopqrstuvwxyz
		, self abcdefghijklmnopqrstuvwxyz
		, self abcdefghijklmnopqrstuvwxyz'
]

{ #category : 'tests - line wrapping' }
EFFormatterTest >> testLongBinaryMessageInParenthesesStaysAligned [

	configurationSelector := #narrowLineConfiguration.
	self
		assertBody: '(self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz) foo'
		isFormattedAs: '(self abcdefghijklmnopqrstuvwxyz
	 , self abcdefghijklmnopqrstuvwxyz
	 , self abcdefghijklmnopqrstuvwxyz) foo'
]

{ #category : 'tests - line wrapping' }
EFFormatterTest >> testLongBinaryMessageStartingAStatementIsIndented [
	"https://github.com/pharo-project/pharo/issues/9373"

	configurationSelector := #narrowLineConfiguration.
	self
		assertBody: 'self abcdefghijklmnopqrstuvwxyz = self abcdefghijklmnopqrstuvwxyz0123456789 ifTrue: [ ^ 0 ]'
		isFormattedAs: 'self abcdefghijklmnopqrstuvwxyz
		= self abcdefghijklmnopqrstuvwxyz0123456789 ifTrue: [ ^ 0 ]'
]

{ #category : 'tests - line wrapping' }
EFFormatterTest >> testLongBinaryStatementInABlockContinuesOnTheSameLevel [

	configurationSelector := #narrowLineConfiguration.
	self
		assertBody: 'self do: [ :e | self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz ]'
		isFormattedAs: 'self do: [ :e |
		self abcdefghijklmnopqrstuvwxyz
			, self abcdefghijklmnopqrstuvwxyz
			, self abcdefghijklmnopqrstuvwxyz ]'
]

{ #category : 'tests - line wrapping' }
EFFormatterTest >> testLongBlockBodyOnANewLineIsIndented [
	"https://github.com/pharo-project/pharo/issues/9373"

	configurationSelector := #narrowLineConfiguration.
	self
		assertBody: '1 to: self size do: [ :i | self abcdefghijklmnopqrstuvwxyz: self abcdef ]'
		isFormattedAs: '1 to: self size do: [ :i |
		self abcdefghijklmnopqrstuvwxyz: self abcdef ]'
]

{ #category : 'tests - line wrapping' }
EFFormatterTest >> testLongReturnedBinaryMessageStaysAlignedWithItsValue [

	configurationSelector := #narrowLineConfiguration.
	self
		assertBody: '^ self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz , self abcdefghijklmnopqrstuvwxyz'
		isFormattedAs: '^ self abcdefghijklmnopqrstuvwxyz
	  , self abcdefghijklmnopqrstuvwxyz
	  , self abcdefghijklmnopqrstuvwxyz'
]
