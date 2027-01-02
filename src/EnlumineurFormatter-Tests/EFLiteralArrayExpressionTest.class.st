Class {
	#name : 'EFLiteralArrayExpressionTest',
	#superclass : 'EFTest',
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'configurations' }
EFLiteralArrayExpressionTest >> basicConfiguration [

	^ self contextClass basicNew
		formatCommentCloseToStatements:false;
		numberOfSpacesInsideArray: 0;
		indentStyle: #tabulation;
		indentExtraSpaces: 0;
		maxLineLength: 70
]

{ #category : 'configurations' }
EFLiteralArrayExpressionTest >> oneSpaceConfiguration [

	^ self contextClass basicNew
		formatCommentCloseToStatements:false;
		numberOfSpacesInsideArray: 1;
		indentStyle: #tabulation;
		indentExtraSpaces: 0;
		maxLineLength: 70
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testBigArray [
	| source |
	configurationSelector := #oneSpaceConfiguration.
	source := self formatExpression:
'#( #( #expr0 #expr1 #expr2 #expr3 #expr4 #expr5 #expr6 #expr7 #expr8 #expr9 #expr10 #expr11 #expr12 #expr13 #expr14 #expr15 #expr16 #expr17 #expr18 #expr19 #expr20 #expr21 #expr22 #expr23 #expr24 ) #( #expr25 #expr26 #expr27 #expr28 #expr29 #expr30 #expr31 #expr32 #expr33 #expr34 #expr35 #expr36 #expr37 #expr38 #expr39 #expr40 #expr41 #expr42 #expr43 #expr44 #expr45 #expr46 #expr47 #expr48 #expr49 ) )'.
	
	self assert: source equals:
'#( #( #expr0 #expr1 #expr2 #expr3 #expr4 #expr5 #expr6 #expr7 #expr8
      #expr9 #expr10 #expr11 #expr12 #expr13 #expr14 #expr15 #expr16
      #expr17 #expr18 #expr19 #expr20 #expr21 #expr22 #expr23 #expr24 )
   #( #expr25 #expr26 #expr27 #expr28 #expr29 #expr30 #expr31 #expr32
      #expr33 #expr34 #expr35 #expr36 #expr37 #expr38 #expr39 #expr40
      #expr41 #expr42 #expr43 #expr44 #expr45 #expr46 #expr47 #expr48
      #expr49 ) )'
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testBigArrayWithExtraSpaces [
	| source |
	configurationSelector := #oneSpaceConfiguration.
	source := self formatExpression:
'#( #( #expr0 #expr1 #expr2 #expr3     #expr4      #expr5 #expr6 #expr7 #expr8     #expr9             #expr10 #expr11 #expr12 #expr13 #expr14 #expr15 #expr16 #expr17 #expr18 #expr19 #expr20 #expr21 #expr22 #expr23 #expr24 ) #(            #expr25 #expr26 #expr27 #expr28 #expr29 #expr30 #expr31 #expr32 #expr33 #expr34 #expr35 #expr36 #expr37 #expr38 #expr39 #expr40 #expr41 #expr42 #expr43 #expr44 #expr45 #expr46 #expr47 #expr48 #expr49 ) )'.
	
	self assert: source equals:
'#( #( #expr0 #expr1 #expr2 #expr3 #expr4 #expr5 #expr6 #expr7 #expr8
      #expr9 #expr10 #expr11 #expr12 #expr13 #expr14 #expr15 #expr16
      #expr17 #expr18 #expr19 #expr20 #expr21 #expr22 #expr23 #expr24 )
   #( #expr25 #expr26 #expr27 #expr28 #expr29 #expr30 #expr31 #expr32
      #expr33 #expr34 #expr35 #expr36 #expr37 #expr38 #expr39 #expr40
      #expr41 #expr42 #expr43 #expr44 #expr45 #expr46 #expr47 #expr48
      #expr49 ) )'
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testByteArrayParenthesis [
	| source |
	configurationSelector := #basicConfiguration.
	source := self formatExpression: '#[1 2 3]'.
	self assert: source equals: '#[1 2 3]'
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testElementThatDoesNotFitStartsANewLine [
	"The short element is written first: only the next one tells that the line would be too long."

	| long |
	configurationSelector := #oneSpaceConfiguration.
	long := String new: 64 withAll: $a.
	self
		assert: (self formatExpression: ('#( #short #{1} )' format: { long }))
		equals: ('#( #short
   #{1} )' format: { long })
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testKeepsSourceOfNumbers [
	| source |
	source := '#( 1 4r33 16r0F 0.02 2e-2 -1 )'.
	configurationSelector := #oneSpaceConfiguration.
	self assert: (self formatExpression: source) equals: source
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testKeepsSourceOfSymbols [
	| source |
	source := '#( #withnumbersign nonumbersign ''string'' )'.
	configurationSelector := #oneSpaceConfiguration.
	self assert: (self formatExpression: source) equals: source
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testNoExtraSpaceArroundParenthesis [
	| source |
	configurationSelector := #basicConfiguration.
	source := self formatExpression: '#(  1 2 3    )  '.
	self assert: source equals: '#(1 2 3)'
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testNoExtraSpaceArroundParenthesis2 [
	| source |
	configurationSelector := #basicConfiguration.
	source := self formatExpression: '#[  1 2 3    ]  '.
	self assert: source equals: '#[1 2 3]'
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testNoExtraSpaceBetweenValue [
	| source |
	configurationSelector := #basicConfiguration.
	source := self formatExpression: '#(1     2       3)'.
	self assert: source equals: '#(1 2 3)'
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testNoExtraSpaceBetweenValue2 [
	| source |
	configurationSelector := #basicConfiguration.
	source := self formatExpression: '#[1     2       3]'.
	self assert: source equals: '#[1 2 3]'
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testOneSpaceInsideArray [
	| source |
	configurationSelector := #oneSpaceConfiguration.
	source := self formatExpression: '#(1 2 3)'.
	self assert: source equals: '#( 1 2 3 )'
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testShortElementAfterALongOneStaysOnTheLine [

	| source |
	configurationSelector := #oneSpaceConfiguration.
	source := '#( #{1} #b )' format: { (String new: 40 withAll: $a) }.
	self assert: (self formatExpression: source) equals: source
]

{ #category : 'tests' }
EFLiteralArrayExpressionTest >> testTwoSpacesInsideArray [
	| source |
	configurationSelector := #twoSpacesConfiguration.
	source := self formatExpression: '#(1 2 3)'.
	self assert: source equals: '#(  1 2 3  )'
]

{ #category : 'configurations' }
EFLiteralArrayExpressionTest >> twoSpacesConfiguration [

	^ self contextClass basicNew
		formatCommentCloseToStatements:false;
		numberOfSpacesInsideArray: 2;
		indentStyle: #tabulation;
		indentExtraSpaces: 0;
		maxLineLength: 70
]
