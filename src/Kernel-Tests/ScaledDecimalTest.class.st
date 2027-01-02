"
I provide a test suite for ScaledDecimal values. Examine my tests to see how SmallIntegers should behave, and see how to use them.
"
Class {
	#name : 'ScaledDecimalTest',
	#superclass : 'ClassTestCase',
	#category : 'Kernel-Tests-Numbers',
	#package : 'Kernel-Tests',
	#tag : 'Numbers'
}

{ #category : 'coverage' }
ScaledDecimalTest >> classToBeTested [

	^ ScaledDecimal
]

{ #category : 'tests - arithmetic' }
ScaledDecimalTest >> testAbs [

	self assert: 1.40s2 abs equals: 1.40s2.
	self assert: -1.40s2 abs equals: 1.40s2
]

{ #category : 'tests' }
ScaledDecimalTest >> testAsNumber [
	"Ensure no loss of precision"

	| sd |
	sd := '1.40s2' asNumber.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: sd scale equals: 2.
	self assert: '1.40s2' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testAsNumberNegatedWithoutDecimalPoint [

	| sd |
	sd := '-123s0' asNumber.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: sd scale equals: 0.
	self assert: '-123s0' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testAsNumberNegatedWithoutDecimalPoint2 [

	| sd |
	sd := '-123s2' asNumber.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: sd scale equals: 2.
	self assert: '-123.00s2' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testAsNumberWithExtendedScale [

	| sd |
	sd := '123s2' asNumber.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: sd scale equals: 2.
	self assert: '123.00s2' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testAsNumberWithRadix [

	| sd |
	sd := '10r-22.2s5' asNumber.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: sd scale equals: 5.
	self assert: '-22.20000s5' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testAsNumberWithSuperfluousDecimalPoint [

	| sd |
	sd := '123.s2' asNumber.
	self deny: ScaledDecimal == sd class description: 'It used to, but this syntax is not valid Smalltalk'
]

{ #category : 'tests' }
ScaledDecimalTest >> testAsNumberWithoutDecimalPoint [

	| sd |
	sd := '123s0' asNumber.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: sd scale equals: 0.
	self assert: '123s0' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testAsNumberWithoutDecimalPoint2 [

	| sd |
	sd := '123s2' asNumber.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: sd scale equals: 2.
	self assert: '123.00s2' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testCoercion [
	#( #* #+ #- #/) do: [:op |
		self assert: (1.0s1 perform: op with: 2) class equals: ScaledDecimal.
		self assert: (1.0s1 perform: op with: 1/2) class equals: ScaledDecimal.
		self deny: (1.0s1 perform: op with: 1.0) class equals: ScaledDecimal.

		self assert: (1 perform: op with: 2.0s1) class equals: ScaledDecimal.
		self assert: (1/2 perform: op with: 2.0s1) class equals: ScaledDecimal.
		self deny: (1.0 perform: op with: 1.0s1) class equals: ScaledDecimal]
]

{ #category : 'tests' }
ScaledDecimalTest >> testConvertFromDecimalFraction [
	"Converting a Fraction with asScaledDecimal use strictly necessary number of decimal places when possible."
	0 to: 11 do: [:pow2 |
		0 to: 11 do: [:pow5 |
			| fraction sd sd2 |
			fraction := 13 / (2 raisedTo: pow2) / (5 raisedTo: pow5).
			sd := fraction asScaledDecimal.
			self assert: sd scale equals: (pow2 max: pow5).
			sd2 := ScaledDecimal readFrom: sd printString.
			self assert: sd equals: sd2]]
]

{ #category : 'tests' }
ScaledDecimalTest >> testConvertFromFloat [

	| aFloat sd f2 diff |
	aFloat := 11/13 asFloat.
	sd := aFloat asScaledDecimal: 2.
	self assert: 2 equals: sd scale.
	self assert: '0.85s2' equals: sd printString.
	self assert: '-0.85s2' equals: sd negated printString.
	f2 := sd asFloat.
	diff := f2 - aFloat.
	self assert: diff abs < 1.0e-9. "actually, f = f2, but this is not a requirement"
]

{ #category : 'tests' }
ScaledDecimalTest >> testConvertFromFraction [

	| sd |
	sd := (13 / 11) asScaledDecimal: 6.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: '1.181818s6' equals: sd printString.
	self assert: 6 equals: sd scale.
	sd := (-13 / 11) asScaledDecimal: 6.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: '-1.181818s6' equals: sd printString.
	self assert: 6 equals: sd scale
]

{ #category : 'tests' }
ScaledDecimalTest >> testConvertFromInteger [
	"Converting an Integer with asScaledDecimal use strictly necessary number of decimal places: 0."

	| sd |
	sd := 13 asScaledDecimal.
	self assert: 0 equals: sd scale.
	self assert: '13s0' equals: sd printString.
	sd := -13 asScaledDecimal.
	self assert: 0 equals: sd scale.
	self assert: '-13s0' equals: sd printString.
	sd := 130000000013 asScaledDecimal.
	self assert: 0 equals: sd scale.
	self assert: '130000000013s0' equals: sd printString.
	sd := -130000000013 asScaledDecimal.
	self assert: 0 equals: sd scale.
	self assert: '-130000000013s0' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testConvertFromIntegerWithScale [
	"Converting an Integer with asScaledDecimal: does now honour the scale passed as message argument."

	| sd |
	sd := 13 asScaledDecimal: 6.
	self assert: 6 equals: sd scale.
	self assert: '13.000000s6' equals: sd printString.
	sd := -13 asScaledDecimal: 4.
	self assert: 4 equals: sd scale.
	self assert: '-13.0000s4' equals: sd printString.
	sd := 130000000013 asScaledDecimal: 3.
	self assert: 3 equals: sd scale.
	self assert: '130000000013.000s3' equals: sd printString.
	sd := -130000000013 asScaledDecimal: 1.
	self assert: 1 equals: sd scale.
	self assert: '-130000000013.0s1' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testConvertFromNonDecimalFraction [
	"Converting a Fraction with asScaledDecimal use default number of decimals when the series of decimals is infinite."
	| defaultNumberOfDecimals |
	defaultNumberOfDecimals := (1/3) asScaledDecimal scale.
	#(6 7 9 11 12 13 14 17 18 19 21 22 23 24) do: [:den |
		| sd sd2 |
		sd := (1/den) asScaledDecimal.
		self assert: sd scale equals: defaultNumberOfDecimals.
		sd2 := ScaledDecimal readFrom: sd printString.
		self deny: sd equals: sd2
		]
]

{ #category : 'tests' }
ScaledDecimalTest >> testHashOfEqualNumbers [
	"Equal numbers have equal hashes, whatever their scale or class"

	{
		(1.00s2 -> 1.0s1).
		(1.00s2 -> 1).
		(1.00s2 -> 1.0).
		(0.50s2 -> 0.5s1).
		(0.50s2 -> (1 / 2)).
		(0.50s2 -> 0.5).
		(-3.25s2 -> (-13 / 4)).
		(((1 / 3) asScaledDecimal: 4) -> (1 / 3)) } do: [ :each |
		self assert: each key equals: each value.
		self assert: each key hash equals: each value hash ].
	self assert: ((Set with: 1.00s2) includes: 1).
	self assert: ((Set with: (1 / 2)) includes: 0.50s2)
]

{ #category : 'tests' }
ScaledDecimalTest >> testLiteral [

	| sd |
	sd := 1.40s2.
	self assert: ScaledDecimal identicalTo: sd class.
	self assert: sd scale equals: 2.
	self assert: '1.40s2' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testMultiplicationDoesNotLoosePrecision [
	"Check that not only the largest scale is considered but the sum of the two scales. See issue #8668"

	self assert: 1.003s3 * 1.006s4 equals: 1.0090180s7.
	self assert: (1.003s3 * 1.006s4) scale equals: 7.
]

{ #category : 'tests' }
ScaledDecimalTest >> testMultiplicationWithNonScaledDecimalDoesNotGainPrecision [
	"Check that integer/fraction does not contribute to the resulting scale, regardless of argument order.
	The behavior previously differed depending on argument ordering. See issue #14238"

	self assert: (1.003s3 * 2) scale equals: 3.
	self assert: (2 * 1.003s3) scale equals: 3.
	self assert: (2.05s * (1 / 2)) scale equals: 2.
	self assert: (1 / 2 * 2.05s) scale equals: 2.
	"We don't try to compute the needed precision for the fraction, just use that from the ScaledDecimal"
	self assert: (2.05s * (1 / 8)) scale equals: 2.
	self assert: (1 / 8 * 2.05s) scale equals: 2
]

{ #category : 'tests' }
ScaledDecimalTest >> testOneRaisedToInteger [
	"One might be handled specially"

	self assert: (1.0s1 raisedToInteger: -1) scale equals: 1.
	self assert: (1.0s1 raisedToInteger: -1) equals: 1.
	self assert: (1.0s1 raisedToInteger: 0) scale equals: 1.
	self assert: (1.0s1 raisedToInteger: 0) equals: 1.
	self assert: (1.0s1 raisedToInteger: 1) scale equals: 1.
	self assert: (1.0s1 raisedToInteger: 1) equals: 1.
	self assert: (1.0s1 raisedToInteger: 2) scale equals: 1.
	self assert: (1.0s1 raisedToInteger: 2) equals: 1
]

{ #category : 'tests' }
ScaledDecimalTest >> testPrintString [
	"The printed representation of a ScaledDecimal is rounded.
	Note that old implementation was truncated."

	| sd |
	sd := (13 / 11) asScaledDecimal: 6.
	self assert: '1.181818s6' equals: sd printString.
	sd := (13 / 11) asScaledDecimal: 5.
	self assert: '1.18182s5' equals: sd printString.
	sd := (13 / 11) asScaledDecimal: 5.
	self deny: '1.18181s5' equals: sd printString
]

{ #category : 'tests' }
ScaledDecimalTest >> testRaisedToInteger [
	"Raising to integer should preserve class and scale"

	self assert: (3.0s1 raisedToInteger: -1) scale equals: 1.
	self assert: (3.0s1 raisedToInteger: -1) equals: (1/3).
	self assert: (3.0s1 raisedToInteger: 0) scale equals: 1.
	self assert: (3.0s1 raisedToInteger: 0) equals: 1.
	self assert: (3.0s1 raisedToInteger: 1) scale equals: 1.
	self assert: (3.0s1 raisedToInteger: 1) equals: 3.
	self assert: (3.0s1 raisedToInteger: 2) scale equals: 1.
	self assert: (3.0s1 raisedToInteger: 2) equals: 9
]

{ #category : 'tests' }
ScaledDecimalTest >> testReadFrom [
	"This is related to http://bugs.squeak.org/view.php?id=6779"

	self should: [(ScaledDecimal readFrom: '5.3') isKindOf: ScaledDecimal]
		description: 'Reading a ScaledDecimal should answer a ScaledDecimal'.
	self should: [((ScaledDecimal readFrom: '5.3') asScaledDecimal: 1) = (53/10 asScaledDecimal: 1)]
		description: 'ScaledDecimal readFrom: should not use Float intermediate because it would introduce round off errors'
]

{ #category : 'tests' }
ScaledDecimalTest >> testRounded [
	self assert: (1999/1000s2) printString equals: '2.00s2'.
	self assert: (-1999/1000s2) printString equals: '-2.00s2'
]

{ #category : 'tests' }
ScaledDecimalTest >> testScaleExtension [

	#( #+ #- #/ ) do: [ :op | "The scale is extended to the larger one in case of arithmetic operation"
		self assert: (2.5s1 perform: op with: 1.000s3) scale equals: 3.
		self assert: (3.5000s4 perform: op with: 1.0s1) scale equals: 4 ].
	"The scale for multiplication is the sum of the operand scales"
	self assert: (2.5s1 * 1.000s3) scale equals: 4.
	self assert: (3.5000s4 * 1.0s1) scale equals: 5
]

{ #category : 'tests' }
ScaledDecimalTest >> testStoreOnRoundTrip [
	"Both results should be 1.
	ScaledDecimal representations are exact
	(though only scale digits or fractional part are printed)"

	self assert: (OpalEvaluator new evaluate: 0.5s1 squared storeString) * 4 equals: 0.5s1 squared * 4.


	"However, exact literals should store literaly
	If not, they would break the decompiler."

	"BUG: i cannot write the test like this:
	self assert:
    		0.5s2 squared storeString = '0.25s2'
	BECAUSE the compiler would consider 0.5s2 as = 0.5s1 and would reuse same slot..."

	self assert: 0.25s2 storeString equals: '0.25s2'
]

{ #category : 'tests' }
ScaledDecimalTest >> testZeroRaisedToInteger [
	"Zero might be handle specially"

	self should: [0.0s1 raisedToInteger: -1] raise: Error.
	self assert: (0.0s1 raisedToInteger: 0) equals: 1.
	self assert: (0.0s1 raisedToInteger: 0) scale equals: 1.
	self assert: (0.0s1 raisedToInteger: 1) equals: 0.
	self assert: (0.0s1 raisedToInteger: 1) scale equals: 1.
	self assert: (0.0s1 raisedToInteger: 2) equals: 0.
	self assert: (0.0s1 raisedToInteger: 2) scale equals: 1
]
