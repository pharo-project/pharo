"
Enlumineur is a replacement of BlueInk pretty printer (now packaged in pharo-contributions/configurableFormatter).

It was developed by Hugo Lasnier during 6 months internship within RMOD and supervised by S. Ducasse and G. Polito during 2019.
The code was revisited and cleaned but there are probably more glitches left. 

Enlumineur enhancements compared to BlueInk are:

- systematic test coverage with more than 270 tests
- full revisiting of settings with description and examples
- no way to break the code by entering a non space character to indent code
- support for {.....} long list
- cleaning coupled settings
- support for to:do: block like statement (multiline arguments)
- removal of ""traditional parentheses"" whatever it meant.
- new line and more indentations after the opening bracket
- A dedicated UI was in preparation but should be redone before introduced in Pharo.
 See package Enlumineur-UI (https://github.com/Ducasse/enlumineur)

Enlumineur should be improved to be able to reformat the full code of Pharo.
The tests are a first step to make sure that we understand what is impacted by a change.

Implementation remarks
	  - willBeMultiline: too costly because it formats the code to see if it fits.
	We should have other heuristics.
	- formatBlock: should be improved and speed up. 
	formatBlock2: is a first alternative but it broke some tests that should be evaluated. 
	- Some Node extensions should be pushed to the packages their belong to. 

"
Class {
	#name : 'EFFormatter',
	#superclass : 'OCAbstractFormatter',
	#instVars : [
		'codeStream',
		'indent',
		'originalSource',
		'lineStart',
		'context',
		'isInCascadeNode',
		'lookAheadCode',
		'mustSkip',
		'doNotFormatMessageSelectors',
		'doNotFormatMethodSelectors',
		'lineIndent',
		'lineCodeStart',
		'isLineEndedByComment'
	],
	#classVars : [
		'DefaultPrettyPrintContext',
		'FormatAsYouReadPolicy'
	],
	#category : 'EnlumineurFormatter-Core',
	#package : 'EnlumineurFormatter',
	#tag : 'Core'
}

{ #category : 'private' }
EFFormatter class >> announceASettingChange [

	self codeSupportAnnouncer announce: EFSettingChanged
]

{ #category : 'private' }
EFFormatter class >> defaultPrettyPrintContext [
	^ DefaultPrettyPrintContext
]

{ #category : 'accessing' }
EFFormatter class >> defaultPrettyPrintContext: aContext [ 
	DefaultPrettyPrintContext := aContext
]

{ #category : 'public' }
EFFormatter class >> format: aParseTree [ 
	^self format: aParseTree withIndents: 0
]

{ #category : 'public' }
EFFormatter class >> format: aParseTree withIndents: anInteger [ 
	^ self new
		indent: anInteger;
		format: aParseTree
]

{ #category : 'accessing' }
EFFormatter class >> formatAsYouReadPolicy [
	^ FormatAsYouReadPolicy
]

{ #category : 'accessing' }
EFFormatter class >> formatAsYouReadPolicy: anObject [
	FormatAsYouReadPolicy := anObject
]

{ #category : 'accessing' }
EFFormatter class >> formatCommentCloseToStatements [
	^ DefaultPrettyPrintContext formatCommentCloseToStatements
]

{ #category : 'accessing' }
EFFormatter class >> formatCommentCloseToStatements: aBoolean [
	DefaultPrettyPrintContext formatCommentCloseToStatements: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> indentString [
	^ DefaultPrettyPrintContext indentString
]

{ #category : 'accessing' }
EFFormatter class >> indentStyle [
	^ DefaultPrettyPrintContext indentStyle
]

{ #category : 'accessing' }
EFFormatter class >> indentStyle: aSymbole [
	DefaultPrettyPrintContext indentStyle: aSymbole.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> indentsForKeywords [
	^ DefaultPrettyPrintContext indentsForKeywords
]

{ #category : 'accessing' }
EFFormatter class >> indentsForKeywords: anInteger [
	DefaultPrettyPrintContext indentsForKeywords: anInteger.
	self announceASettingChange
]

{ #category : 'class initialization' }
EFFormatter class >> initialize [

	FormatAsYouReadPolicy := false.
	DefaultPrettyPrintContext := EFContext new
]

{ #category : 'private' }
EFFormatter class >> isPrettyPrinter [
	^ true
]

{ #category : 'accessing' }
EFFormatter class >> keepBlockInMessage [
	"Return a boolean for 
		1 to: 4 do: [ :i | 
			
	vs. 
	
		1 to: 4 do: 
			[ :i |"
		
	^ DefaultPrettyPrintContext keepBlockInMessage
]

{ #category : 'accessing' }
EFFormatter class >> keepBlockInMessage: aBoolean [
	DefaultPrettyPrintContext keepBlockInMessage: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> lineUpBlockBrackets [
	^ DefaultPrettyPrintContext lineUpBlockBrackets
]

{ #category : 'accessing' }
EFFormatter class >> lineUpBlockBrackets: aBoolean [
	DefaultPrettyPrintContext lineUpBlockBrackets: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> maxLineLength [
	^ DefaultPrettyPrintContext maxLineLength
]

{ #category : 'accessing' }
EFFormatter class >> maxLineLength: anInteger [
	DefaultPrettyPrintContext maxLineLength: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> methodSignatureOnMultipleLines [
	^ DefaultPrettyPrintContext methodSignatureOnMultipleLines
]

{ #category : 'accessing' }
EFFormatter class >> methodSignatureOnMultipleLines: aBoolean [
	DefaultPrettyPrintContext methodSignatureOnMultipleLines: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> minimumNewLinesBetweenStatements [
	^ DefaultPrettyPrintContext minimumNewLinesBetweenStatements
]

{ #category : 'accessing' }
EFFormatter class >> minimumNewLinesBetweenStatements: anInteger [
	DefaultPrettyPrintContext minimumNewLinesBetweenStatements: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> multiLineMessages [
	^ DefaultPrettyPrintContext multiLineMessages
]

{ #category : 'accessing' }
EFFormatter class >> multiLineMessages: aString [
	DefaultPrettyPrintContext multiLineMessages: aString.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> newLineAfterCascade [
	^ DefaultPrettyPrintContext newLineAfterCascade
]

{ #category : 'accessing' }
EFFormatter class >> newLineAfterCascade: aBoolean [
	DefaultPrettyPrintContext newLineAfterCascade: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> newLineBeforeFirstCascade [
	^ DefaultPrettyPrintContext newLineBeforeFirstCascade
]

{ #category : 'accessing' }
EFFormatter class >> newLineBeforeFirstCascade: aBoolean [
	DefaultPrettyPrintContext newLineBeforeFirstCascade: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> newLineBeforeFirstKeyword [
	^ DefaultPrettyPrintContext newLineBeforeFirstKeyword
]

{ #category : 'accessing' }
EFFormatter class >> newLineBeforeFirstKeyword: aBoolean [
	DefaultPrettyPrintContext newLineBeforeFirstKeyword: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfArgumentsForMultiLine [
	^ DefaultPrettyPrintContext numberOfArgumentsForMultiLine
]

{ #category : 'accessing' }
EFFormatter class >> numberOfArgumentsForMultiLine: anInteger [
	DefaultPrettyPrintContext numberOfArgumentsForMultiLine: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfNewLinesAfterMethodComment [
	^ DefaultPrettyPrintContext numberOfNewLinesAfterMethodComment
]

{ #category : 'accessing' }
EFFormatter class >> numberOfNewLinesAfterMethodComment: anInteger [
	DefaultPrettyPrintContext numberOfNewLinesAfterMethodComment: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfNewLinesAfterMethodSignature [
	^ DefaultPrettyPrintContext numberOfNewLinesAfterMethodSignature
]

{ #category : 'accessing' }
EFFormatter class >> numberOfNewLinesAfterMethodSignature: anInteger [
	DefaultPrettyPrintContext numberOfNewLinesAfterMethodSignature: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfNewLinesAfterMethodSignatureWithMethodComment [
	^ DefaultPrettyPrintContext numberOfNewLinesAfterMethodSignatureWithMethodComment
]

{ #category : 'accessing' }
EFFormatter class >> numberOfNewLinesAfterMethodSignatureWithMethodComment: anInteger [
	DefaultPrettyPrintContext numberOfNewLinesAfterMethodSignatureWithMethodComment: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfNewLinesAfterTemporaries [
	^ DefaultPrettyPrintContext numberOfNewLinesAfterTemporaries
]

{ #category : 'accessing' }
EFFormatter class >> numberOfNewLinesAfterTemporaries: anInteger [
	DefaultPrettyPrintContext numberOfNewLinesAfterTemporaries: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesAfterCaretSymbolInReturn [
	^ DefaultPrettyPrintContext numberOfSpacesAfterCaretSymbolInReturn
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesAfterCaretSymbolInReturn: anInteger [
	DefaultPrettyPrintContext numberOfSpacesAfterCaretSymbolInReturn: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesBeforeDotInDynamicArray [
	^ DefaultPrettyPrintContext numberOfSpacesBeforeDotInDynamicArray
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesInIndent [
	^ DefaultPrettyPrintContext numberOfSpacesInIndent
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesInIndent: anInteger [
	DefaultPrettyPrintContext numberOfSpacesInIndent: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesInsideArray [
	^ DefaultPrettyPrintContext numberOfSpacesInsideArray
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesInsideArray: anInteger [
	DefaultPrettyPrintContext numberOfSpacesInsideArray: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesInsideBlock [
	^ DefaultPrettyPrintContext numberOfSpacesInsideBlock
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesInsideBlock: anInteger [
	DefaultPrettyPrintContext numberOfSpacesInsideBlock: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesInsideParentheses [
	^ DefaultPrettyPrintContext numberOfSpacesInsideParentheses
]

{ #category : 'accessing' }
EFFormatter class >> numberOfSpacesInsideParentheses: anInteger [
	DefaultPrettyPrintContext numberOfSpacesInsideParentheses: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> oneLineMessages [
	^ DefaultPrettyPrintContext oneLineMessages
]

{ #category : 'accessing' }
EFFormatter class >> oneLineMessages: aString [
	DefaultPrettyPrintContext oneLineMessages: aString.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> periodAtEndOfBlock [
	^ DefaultPrettyPrintContext periodAtEndOfBlock
]

{ #category : 'accessing' }
EFFormatter class >> periodAtEndOfBlock: aBoolean [
	DefaultPrettyPrintContext periodAtEndOfBlock: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> periodAtEndOfMethod [
	^ DefaultPrettyPrintContext periodAtEndOfMethod
]

{ #category : 'accessing' }
EFFormatter class >> periodAtEndOfMethod: aBoolean [
	DefaultPrettyPrintContext periodAtEndOfMethod: aBoolean.
	self announceASettingChange
]

{ #category : 'priority' }
EFFormatter class >> priority [
	
	^ 10
]

{ #category : 'accessing' }
EFFormatter class >> retainBlankLinesBeforeComments [
	^ DefaultPrettyPrintContext retainBlankLinesBeforeComments
]

{ #category : 'accessing' }
EFFormatter class >> retainBlankLinesBeforeComments: aBoolean [
	DefaultPrettyPrintContext retainBlankLinesBeforeComments: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> retainBlankLinesBetweenStatements [
	^ DefaultPrettyPrintContext retainBlankLinesBetweenStatements
]

{ #category : 'accessing' }
EFFormatter class >> retainBlankLinesBetweenStatements: aBoolean [
	DefaultPrettyPrintContext retainBlankLinesBetweenStatements: aBoolean.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> selectorAndArgumentCombinedMaxSize [
	^ DefaultPrettyPrintContext selectorAndArgumentCombinedMaxSize
]

{ #category : 'accessing' }
EFFormatter class >> selectorAndArgumentCombinedMaxSize: anInteger [
	DefaultPrettyPrintContext selectorAndArgumentCombinedMaxSize: anInteger.
	self announceASettingChange
]

{ #category : 'accessing' }
EFFormatter class >> settingGroup [
	^ #Enlumineur
]

{ #category : 'settings' }
EFFormatter class >> settingsAlignBlockBrackets: aBuilder [

	(aBuilder setting: #lineUpBlockBrackets)
		label: 'Align block brackets';
		defaultValue: false;
		description: 'Place a new line before closing a multiline block.
This gives a C-like syntax in Pharo .

When lineUpBlockBrackets is set to true

1 to: 4 do: [ Transcript
		show: i;
		cr
	]

When lineUpBlockBrackets is set to false
1 to: 4 do: [ Transcript
		show: i;
		cr ]
'
]

{ #category : 'settings' }
EFFormatter class >> settingsCommentCloseToStatement: aBuilder [

	(aBuilder setting: #formatCommentCloseToStatements)
		label: 'Place comment close to expression';
		defaultValue: true;
		description: 'This setting places a comment close to an expression before the separator. 
	
When formatCommentCloseToStatements is set to true
 1+1."We do an addition" 2+2

When formatCommentCloseToStatements is set to false
 1+1"We do an addition". 2+2'
]

{ #category : 'settings' }
EFFormatter class >> settingsIndentStyle: aBuilder [

	(aBuilder pickOne: #indentStyle)
		label: 'Indent Style';
		domainValues:#(#tabulation #space);
		description: 'Set the character used for an indentation, it can be space or tabulation. When a space is used you can decide how many spaces are used using numberOfSpacesInIndent.		
Exemple:
aBoolean
	ifTrue:[^1]
	ifFalse:[^0] is the result for tabulation.'
]

{ #category : 'settings' }
EFFormatter class >> settingsIndentsForKeywords: aBuilder [

	(aBuilder setting: #indentsForKeywords)
		defaultValue: 1;
		label: 'Indents for keywords';
		description: 'Number of indentations before each keyword of a multiline message. 
For example:
aBoolean:
		ifTrue:[^1]
		ifFalse:[^0]
is the result for 2 indents'
]

{ #category : 'settings' }
EFFormatter class >> settingsKeepBlockInMessage: aBuilder [

	(aBuilder setting: #keepBlockInMessage)
		label: 'Keep block in message';
		defaultValue: true;
		description: 'Keep the begining of the block on the line of the message

When keepBlockInMessage is true: 
1 to: 4 do: [ :i | 
		Transcript
			show: i;cr]
		

When keepBlockInMessage is false: 		
1 to: 4 do:
	[ :i | 
	Transcript
		show: i;
		cr ]
'
]

{ #category : 'settings' }
EFFormatter class >> settingsMaxLineLength: aBuilder [

	(aBuilder setting: #maxLineLength)
		label: 'Max line length';
		defaultValue: 70;
		description: 'Set the maximum possible length of a line.
For example:
1 + 2 + 3 + 4
	+ 5 + 6
is the result for 14'
]

{ #category : 'settings' }
EFFormatter class >> settingsMethodSignatureOnMultipleLines: aBuilder [

	(aBuilder setting: #methodSignatureOnMultipleLines)
		label: 'Method signature on multiple lines';
		defaultValue: false;
		description: 'Write a multiline method signature on multiple lines only if set to true.
Pay attention the fact that a method signature is considered multilined depends of the setting selectorAndArgumentCombinedMaxSize).

For example: the method myMethod:foo: will be shown as 

myMethod: arg1
	foo: arg2

is the result of having methodSignatureOnMultipleLines set to true and selectorAndArgumentCombinedMaxSize set to 6'
]

{ #category : 'settings' }
EFFormatter class >> settingsMinimumNewLinesBetweenStatements: aBuilder [

	(aBuilder setting: #minimumNewLinesBetweenStatements)
		label: 'Minimum new lines between statements';
		defaultValue: 1;
		description: 'Set the number of new lines between each statement. Its value is usually 0 or 1.

The following is obtained by setting minimumNewLinesBetweenStatements to 2.
	1+1.
	
	2+2.
	
	3+3
'
]

{ #category : 'settings' }
EFFormatter class >> settingsMultiLineMessages: aBuilder [

	(aBuilder setting: #multiLineMessages)
		label: 'Multi line messages';
		defaultValue: 'ifTrue:ifFalse: ifFalse:ifTrue: ifTrue: ifFalse: on:do: ensure: ifCurtailed:';
		readBlock: [ ' ' join: self multiLineMessages ];
		description: 'A string containing all the selector names that should be written on multiple lines.
		
Example:
aBoolean
	ifTrue: [ 1 ]
	ifFalse: [ 0 ]
is the result if ifTrue:ifFalse is in the string'
]

{ #category : 'settings' }
EFFormatter class >> settingsNewLineAfterCascade: aBuilder [

	(aBuilder setting: #newLineAfterCascade)
		label: 'New line after cascade';
		defaultValue: true;
		description: 'To add to a new line after each message in a cascade.

When newLineAfterCascade is set to false.

OrderedCollection new
	add: 1; add: 2; add: 3
	
When newLineAfterCascade is set to true.

OrderedCollection new
	add: 1;
	add: 2;
	add: 3
'
]

{ #category : 'settings' }
EFFormatter class >> settingsNewLineBeforeFirstCascade: aBuilder [

	(aBuilder setting: #newLineBeforeFirstCascade)
		label: 'New line before cascade';
		defaultValue: true;
		description: 'To add a new line before the messages participating in a cascade.

When newLineBeforeFirstCascade set to false

OrderedCollection new add: 1;
	add: 2;
	add: 3

When newLineBeforeFirstCascade set to true

OrderedCollection new
	add: 1;
	add: 2;
	add: 3
'
]

{ #category : 'settings' }
EFFormatter class >> settingsNewLineBeforeFirstKeyword: aBuilder [

	(aBuilder setting: #newLineBeforeFirstKeyword)
		label: 'New line before first keyword';
		defaultValue: true;
		description:
			'To add a new line before the first keyword parameter of a message. This can be useful combined with other settings.

When newLineBeforeFirstKeyword is set to true

1
between: 0 and: 4


When newLineBeforeFirstKeyword is set to false

1 between: 0 and: 4

'
]

{ #category : 'settings' }
EFFormatter class >> settingsNewLinesAfterMethodComment: aBuilder [

	(aBuilder setting: #numberOfNewLinesAfterMethodComment)
		label: 'New lines after method comment';
		defaultValue: 2;
		description: 'Set the number of new lines after the comment of a method.
		
When numberOfNewLinesAfterMethodComment is set to 2

myMethod
	"myComment"

	^ true
'
]

{ #category : 'settings' }
EFFormatter class >> settingsNewLinesAfterMethodSignature: aBuilder [

	(aBuilder setting: #numberOfNewLinesAfterMethodSignature)
		label: 'New lines after method signature for method without a method comment';
		defaultValue: 2;
		description: 'To set the number of new lines directly after the method signature for a method without a method comment.
When numberOfNewLinesAfterMethodSignature is set to 2 new lines

myMethod: arg

	^ true
'
]

{ #category : 'settings' }
EFFormatter class >> settingsNewLinesAfterMethodSignatureWithMethodComment: aBuilder [

	(aBuilder setting: #numberOfNewLinesAfterMethodSignatureWithMethodComment)
		label: 'New lines after method signature for method with a method comment';
		defaultValue: 1;
		description: 'To set the number of new lines directly after the method signature for a method with a method comment.
When numberOfNewLinesAfterMethodSignature is set to 1 new lines

myMethod: arg
	"myComment"
	
	^ true
'
]

{ #category : 'settings' }
EFFormatter class >> settingsNewLinesAfterTemporaries: aBuilder [

	(aBuilder setting: #numberOfNewLinesAfterTemporaries)
		label: 'New lines after temporaries';
		defaultValue: 1;
		description: 'To set the number of new lines after the temporaries declaration.

For example setting numberOfNewLinesAfterTemporaries to 2 produces
myMethod
	| a |

	a := 1
'
]

{ #category : 'settings' }
EFFormatter class >> settingsNumberOfArgumentsForMultiLine: aBuilder [

	(aBuilder setting: #numberOfArgumentsForMultiLine)
		label: 'Number of arguments for multiLine';
		defaultValue: 4;
		description: 'To set the number of argument that a message must have to be considered as a multiline message. 

For example when set to 2 we obtain

1
	between: 0
	and: 5
'
]

{ #category : 'settings' }
EFFormatter class >> settingsNumberOfSpacesInIndent: aBuilder [

	(aBuilder setting: #numberOfSpacesInIndent)
		label: 'Number of spaces in indent';
		defaultValue: 3;
		description: 'Set the number of spaces representing an indentation if indentStyle is set to space.

The following is the result for 5.

aBoolean
     ifTrue:[ 1 ]
     ifFalse:[ 0 ]
'
]

{ #category : 'settings' }
EFFormatter class >> settingsOn: aBuilder [

	<systemsettings>
	(aBuilder group: self settingGroup)
		target: self;
		parentName: #codeFormatters;
		label: 'Enlumineur Pretty Printer';
		description: 'Settings related to automatic code formatting';
		with: [
				self
					settingsMaxLineLength: aBuilder;
					settingsCommentCloseToStatement: aBuilder;
					settingsIndentStyle: aBuilder;
					settingsNumberOfSpacesInIndent: aBuilder;
					settingsIndentsForKeywords: aBuilder;
					settingsKeepBlockInMessage: aBuilder;
					settingsAlignBlockBrackets: aBuilder;
					settingsMethodSignatureOnMultipleLines: aBuilder;
					settingsOneLineMessages: aBuilder;
					settingsMultiLineMessages: aBuilder;
					settingsMinimumNewLinesBetweenStatements: aBuilder;
					settingsNewLineAfterCascade: aBuilder;
					settingsNewLineBeforeFirstCascade: aBuilder;
					settingsNewLineBeforeFirstKeyword: aBuilder;
					settingsNewLinesAfterMethodComment: aBuilder;
					settingsNewLinesAfterMethodSignature: aBuilder;
					settingsNewLinesAfterMethodSignatureWithMethodComment: aBuilder;
					settingsNewLinesAfterTemporaries: aBuilder;
					settingsNumberOfArgumentsForMultiLine: aBuilder;
					settingsPeriodAtEndOfBlock: aBuilder;
					settingsPeriodAtEndOfMethod: aBuilder;
					settingsRetainBlankLinesBeforeComments: aBuilder;
					settingsRetainBlankLinesBetweenStatements: aBuilder;
					settingsSelectorAndArgumentCombinedMaxSize: aBuilder;
					settingsSpacesAfterCaretSymbolInReturn: aBuilder;
					settingsSpacesInsideBlocks: aBuilder;
					settingsSpacesInsideParentheses: aBuilder;
					settingsSpacesInsideArray: aBuilder;
					settingsUseBasicCommentFormat: aBuilder ]
]

{ #category : 'settings' }
EFFormatter class >> settingsOneLineMessages: aBuilder [

	(aBuilder setting: #oneLineMessages)
		label: 'One line messages';
		defaultValue: 'to: to:do: to:by: to:by:do:';
		readBlock: [ ' ' join: self oneLineMessages ];
		description: 'All the messages listed in this setting will be formatted on one single line. 
		
If we include todo: in the oneLineMessages we get 

1 to: 4 do: [ :i | Transcript show: i ]'
]

{ #category : 'settings' }
EFFormatter class >> settingsPeriodAtEndOfBlock: aBuilder [

	(aBuilder setting: #periodAtEndOfBlock)
		label: 'Period at end of block body';
		defaultValue: false;
		description: 'This settings puts a period after the last expression of a block.

Example: when set to true

	1 to:10 do: [:i | i+1.]

'
]

{ #category : 'settings' }
EFFormatter class >> settingsPeriodAtEndOfMethod: aBuilder [

	(aBuilder setting: #periodAtEndOfMethod)
		label: 'Period at end of method';
		defaultValue: false;
		description: 'This setting puts a period after the last expression of a method.
		
For example: when set to true

myMethod
	^ true.

'
]

{ #category : 'settings' }
EFFormatter class >> settingsRetainBlankLinesBeforeComments: aBuilder [

	(aBuilder setting: #retainBlankLinesBeforeComments)
		label: 'Retain blank lines before comments';
		defaultValue: true;
		description: 'Keep blank lines which are before comments. 

For example, when set to true the formatter will not change the following

	|a b|
	a :=1.
	
	"Comment"
	b :=2
'
]

{ #category : 'settings' }
EFFormatter class >> settingsRetainBlankLinesBetweenStatements: aBuilder [

	(aBuilder setting: #retainBlankLinesBetweenStatements)
		label: 'Retain blank lines between statements';
		defaultValue: true;
		description: 'Keep blank lines which are between statements.
		
For example: when set to true the formatter will not change the following: 
| a b c |
a := 1.


b := 2.

c := a + b
'
]

{ #category : 'settings' }
EFFormatter class >> settingsSelectorAndArgumentCombinedMaxSize: aBuilder [

	(aBuilder setting: #selectorAndArgumentCombinedMaxSize)
		label: 'Selector and argument combined in method signature max size';
		defaultValue: 40;
		description: 'the maximum length a selector and his argument can be before the message is considered multiline
		(depends of the setting methodSignatureOnMultipleLines 
		which will write the message on multiple lines only if is set to true)
		
Example:
myMethod: argument1
	and: argument2
	is the result if the max size settings is 12 or less
	and methodSignatureOnMultipleLines is set to true'
]

{ #category : 'settings' }
EFFormatter class >> settingsSpacesAfterCaretSymbolInReturn: aBuilder [

	(aBuilder setting: #numberOfSpacesAfterCaretSymbolInReturn)
		label: 'Spaces following caret symbol in return';
		defaultValue: 1;
		description: 'Number of spaces expressed that is put just after the caret (^) of a return expression. 
For example: ^   self is the result for 3 spaces'
]

{ #category : 'settings' }
EFFormatter class >> settingsSpacesBeforeDotInDynamicArray: aBuilder [

	(aBuilder setting: #numberOfSpacesBeforeDotInDynamicArray)
		label: 'Spaces before separating period in dynamic array';
		description: 'To set the number of spaces before the separating period in dynamic array { 1here. 2})
for example, when set to one space: {1 . 2 . 3}, 

when set to zero space: {1. 2. 3}'
]

{ #category : 'settings' }
EFFormatter class >> settingsSpacesInsideArray: aBuilder [

	(aBuilder setting: #numberOfSpacesInsideArray)
		label: 'Spaces inside arrays #( here ) or { there }';
		defaultValue: 1;
		description: 'Set the number of spaces after the opening and before the closing symbols of an array.
		
For example, we get the following wehn set to 3 spaces: 
#(   1 2 3   )
{   1. 2. 3.   }
'
]

{ #category : 'settings' }
EFFormatter class >> settingsSpacesInsideBlocks: aBuilder [

	(aBuilder setting: #numberOfSpacesInsideBlock)
		label: 'Spaces inside blocks [ here ]';
		defaultValue: 1;
		description: 'Set the number of spaces after the opening and before the closing brackets.

For example, when set to 3 spaces we get
[   :i | Transcript show: i   ]'
]

{ #category : 'settings' }
EFFormatter class >> settingsSpacesInsideParentheses: aBuilder [

	(aBuilder setting: #numberOfSpacesInsideParentheses)
		label: 'Spaces inside parentheses ( here )';
		defaultValue: 0;
		description: 'Sets the number of spaces after the opening and before the closing parentheses.
For example: (   1 + 2   ) is the result for 3 spaces'
]

{ #category : 'settings' }
EFFormatter class >> settingsUseBasicCommentFormat: aBuilder [

	(aBuilder setting: #useBasicCommentFormat)
		label: 'Use basic comment format';
		defaultValue: true;
		description: 'Leave the comment unchanged and do not resize comment.'
]

{ #category : 'accessing' }
EFFormatter class >> spacesAfterCaretSymbolInReturnString [
	^ DefaultPrettyPrintContext spacesAfterCaretSymbolInReturnString
]

{ #category : 'accessing' }
EFFormatter class >> spacesInsideBlocksString [
	^ DefaultPrettyPrintContext spacesInsideBlocksString
]

{ #category : 'accessing' }
EFFormatter class >> spacesInsideParenthesesString [
	^ DefaultPrettyPrintContext spacesInsideParenthesesString
]

{ #category : 'accessing' }
EFFormatter class >> useBasicCommentFormat [
	^ DefaultPrettyPrintContext useBasicCommentFormat
]

{ #category : 'accessing' }
EFFormatter class >> useBasicCommentFormat: aBoolean [
	DefaultPrettyPrintContext useBasicCommentFormat: aBoolean.
	self announceASettingChange
]

{ #category : 'private' }
EFFormatter >> addNewLinesBeforeStatementStartingAt: anInteger [ 
	| newLines |
	newLines := self minimumNewLinesBetweenStatements 
				max: (self retainBlankLinesBetweenStatements 
						ifTrue: [ self newLinesBeforeStartingAt: anInteger ]
						ifFalse: [ 0 ]).
	newLines = 0 
		ifTrue: [ self space ] 
		ifFalse: [ self newLines: newLines ]
]

{ #category : 'private' }
EFFormatter >> addSpaceIfNeededForLastArgument: aPragmaNode [
	aPragmaNode isUnary
		ifTrue: [ ^ self ].
	(self pragmaArgumentNeedsSeparator: aPragmaNode arguments last)
		ifTrue: [ self space ]
]

{ #category : 'public interface' }
EFFormatter >> addToUnformattedMessageSelectors: aCol [
	"Add message selectors that should not be formatted."
	
	doNotFormatMessageSelectors addAll: aCol
]

{ #category : 'public interface' }
EFFormatter >> addToUnformattedMethodSelectors: aCol [
	"Add method selectors for method that should not be formatted.
	Not that this is different from messages."
	
	doNotFormatMethodSelectors addAll: aCol
]

{ #category : 'private' }
EFFormatter >> areArgumentsTooLong: anArray [

	| size |
	size := anArray sum: [ :each | each name size ].
	^ self isLineTooLongWithNewCharacters: size
]

{ #category : 'private' }
EFFormatter >> basicFormatCommentFor: aComment [
	codeStream
		nextPut: $";
		nextPutAll: (aComment contents escapeCharacter: $");
		nextPut: $"
]

{ #category : 'private' }
EFFormatter >> bracketWith: bracketString around: aBlock [

	bracketString isEmpty ifTrue: [ ^ aBlock value ].
	codeStream nextPut: bracketString first.
	^ aBlock ensure: [ self closeBracket: bracketString last ]
]

{ #category : 'private' }
EFFormatter >> bracketWith: bracketString around: aBlock indentExtraSpaces: anInteger [

	bracketString isEmpty ifTrue: [ ^ aBlock value ].
	codeStream nextPut: bracketString first.
	^ [ self indentExtraSpaces: anInteger around: aBlock ] ensure: [ self closeBracket: bracketString last ]
]

{ #category : 'private' }
EFFormatter >> characterSeparatorMethodSignatureFor: aMethodNode [
	^ (self needsMethodSignatureOnMultipleLinesFor: aMethodNode)
			ifTrue: [ self newLine ]
			ifFalse: [ self space ]
]

{ #category : 'private' }
EFFormatter >> cleanSpacesAtTheEnd [

	[ codeStream peekLast = Character space ] whileTrue: [
		codeStream back ]
]

{ #category : 'private' }
EFFormatter >> closeBracket: aCharacter [
	"The line does not end with a comment any more."

	codeStream nextPut: aCharacter.
	isLineEndedByComment := false
]

{ #category : 'accessing' }
EFFormatter >> codeStream [
	^ codeStream
]

{ #category : 'accessing' }
EFFormatter >> codeStream: anObject [
	codeStream := anObject
]

{ #category : 'private - comments' }
EFFormatter >> commentsAfter: aNode [
	"Answer the comments of aNode that are after it in the original source, its parentheses included."

	^ aNode comments select: [ :each | each start > aNode stop ]
]

{ #category : 'private - comments' }
EFFormatter >> commentsAfterPragmaAt: anIndex of: aMethodNode [
	"Answer the comments between a pragma and the next one, or the body when it is the last one."

	| pragmas |
	pragmas := aMethodNode pragmas.
	(self havePositions: pragmas) ifFalse: [ ^ #(  ) ].
	^ aMethodNode comments select: [ :each |
		  each start > (pragmas at: anIndex) start and: [ anIndex = pragmas size or: [ each start < (pragmas at: anIndex + 1) start ] ] ]
]

{ #category : 'private - comments' }
EFFormatter >> commentsAfterSelectorInside: aNode [
	"Answer the comments inside aNode that are not written before a selector."

	aNode isMessage ifFalse: [ ^ self commentsInside: aNode ].
	^ (self commentsInside: aNode) reject: [ :each | each start < (self selectorStartOf: aNode) ]
]

{ #category : 'private - comments' }
EFFormatter >> commentsBefore: aNode [
	"Answer the comments that are before aNode in the original source, as in ^ ""why"" aNode.
	The comments that are before an opening parenthesis belong to the first node inside the parentheses."

	| candidates |
	candidates := (self needsParenthesisFor: aNode)
		              ifTrue: [ (self firstNodeOf: aNode) comments ]
		              ifFalse: [ aNode comments ].
	^ candidates select: [ :each | each start < aNode start and: [ (self isComment: each beforeParenthesesAround: aNode) not ] ]
]

{ #category : 'private - comments' }
EFFormatter >> commentsBeforePragmasOf: aMethodNode [

	(aMethodNode pragmas isEmpty or: [ (self havePositions: aMethodNode pragmas) not ]) ifTrue: [ ^ aMethodNode comments ].
	^ aMethodNode comments select: [ :each | each start < aMethodNode pragmas first start ]
]

{ #category : 'private - comments' }
EFFormatter >> commentsBeforeSelectorOf: aMessageNode [
	"Answer the comments between the receiver and the selector of aMessageNode, as in a foo ""why"" bar baz. The parser gives them to the last message of a chain of unary messages."

	| comments message |
	comments := OrderedCollection new.
	message := aMessageNode.
	[
	comments addAll: (message comments select: [ :each |
			 each start > aMessageNode receiver stop and: [ each start < (self selectorStartOf: aMessageNode) ] ]).
	message parent isNotNil and: [ message parent isMessage and: [ message parent receiver == message ] ] ] whileTrue: [ message := message parent ].
	^ comments
]

{ #category : 'private - comments' }
EFFormatter >> commentsEndingStatement: aNode [
	"Answer the comments that follow all the code of aNode, its parentheses included."

	| lastPart comments |
	comments := self commentsAfter: aNode.
	lastPart := self lastPartOf: aNode.
	(lastPart isNil or: [ self needsParenthesisFor: aNode ]) ifTrue: [ ^ comments ].
	^ (self commentsEndingStatement: lastPart) , comments
]

{ #category : 'private - comments' }
EFFormatter >> commentsInLiteralArray: aLiteralArrayNode [
	"Answer the comments between the elements of aLiteralArrayNode. The parser gives the comments of nested literal arrays to the outermost one."

	| outermost nested |
	outermost := aLiteralArrayNode.
	[ outermost parent isNotNil and: [ outermost parent isLiteralArray ] ] whileTrue: [ outermost := outermost parent ].
	outermost comments ifEmpty: [ ^ #(  ) ].
	nested := aLiteralArrayNode contents select: [ :each | each isLiteralArray ].
	^ outermost comments select: [ :comment |
		  (comment start between: aLiteralArrayNode start and: aLiteralArrayNode stop) and: [
			  nested noneSatisfy: [ :each | comment start between: each start and: each stop ] ] ]
]

{ #category : 'private - comments' }
EFFormatter >> commentsInside: aNode [
	"Answer the comments of aNode that are between its first and its last characters in the original source, its parentheses included."

	^ aNode comments select: [ :each | each start between: aNode start and: aNode stop ]
]

{ #category : 'private - comments' }
EFFormatter >> commentsOnSemicolonLineBefore: aCascadedMessage [
	"Answer the comments that end the line of the semicolon preceding aCascadedMessage."

	| comments |
	comments := self commentsInside: aCascadedMessage.
	comments := comments copyFrom: 1 to: (comments
			            detectIndex: [ :each | (self newLinesBeforeStartingAt: each start) > 0 ]
			            ifNone: [ comments size + 1 ]) - 1.
	^ (comments isNotEmpty and: [ self isFollowedByNewLine: comments last ])
		  ifTrue: [ comments ]
		  ifFalse: [ #(  ) ]
]

{ #category : 'private' }
EFFormatter >> currentLineLength [
	^ codeStream position - lineStart
]

{ #category : 'testing' }
EFFormatter >> endsReceiver: aNode [
	"Answer whether the code that follows aNode is the selector of a message."

	| parent |
	parent := aNode parent ifNil: [ ^ false ].
	(parent isMessage and: [ parent receiver == aNode ]) ifTrue: [ ^ true ].
	^ (self lastPartOf: parent) == aNode and: [ (self needsParenthesisFor: parent) not and: [ self endsReceiver: parent ] ]
]

{ #category : 'private - comments' }
EFFormatter >> endsStatement: aNode [
	"Answer whether no code of the statement containing aNode follows aNode. The comments after such a node are written after the period."

	| parent |
	parent := aNode parent ifNil: [ ^ false ].
	(parent isSequence or: [ parent isDynamicArray ]) ifTrue: [ ^ true ].
	^ (self lastPartOf: parent) == aNode and: [ (self needsParenthesisFor: parent) not and: [ self endsStatement: parent ] ]
]

{ #category : 'private - comments' }
EFFormatter >> firstNodeOf: aNode [

	^ (self firstPartOf: aNode)
		  ifNil: [ aNode ]
		  ifNotNil: [ :part | self firstNodeOf: part ]
]

{ #category : 'private - comments' }
EFFormatter >> firstPartOf: aNode [
	"Answer the node that starts the code of aNode, nil when it is not another node."

	(aNode isMessage or: [ aNode isCascade ]) ifTrue: [ ^ aNode receiver ].
	aNode isAssignment ifTrue: [ ^ aNode variable ].
	^ nil
]

{ #category : 'private - formatting' }
EFFormatter >> firstSeparatorShouldNotPassLine: aMessageNode [
	"predicate that tells if the keyword should be forced to be on the same line."

	^ aMessageNode isKeyword
		and: [ aMessageNode arguments size <= 1
				or: [ self newLineBeforeFirstKeyword not ] ]
]

{ #category : 'public interface' }
EFFormatter >> format: aParseTree [

	self startFormatting: aParseTree.
	self visitNode: aParseTree.
	mustSkip ifTrue: [ ^ originalSource ].
	"The comments that end a statement are written by the node containing it. Nobody writes them when the statement is formatted alone."
	(self formatCommentCloseToStatements and: [ self endsStatement: aParseTree ]) ifTrue: [
		self formatComments: (self commentsEndingStatement: aParseTree) ].
	^ codeStream contents
]

{ #category : 'private - formatting' }
EFFormatter >> formatArray: anArrayNode [

	| statements |
	statements := anArrayNode statements.
	"A comment before the first element can end its line."
	isLineEndedByComment
		ifTrue: [ self indentAround: [ self newLine ] ]
		ifFalse: [ codeStream nextPutAll: self spacesInsideArray ].
	(statements allSatisfy: [ :each | each class = OCLiteralValueNode and: [ each comments isEmpty ] ])
		ifTrue: [ statements doWithIndex: [ :each :index |
				index > 1 ifTrue: [
					(self isLineTooLongWithNode: each)
						ifTrue: [ codeStream nextPutAll: self spacesBeforeDotInDynamicArray; nextPut: $..
							self newLine ]
						ifFalse: [ codeStream nextPutAll: self spacesBeforeDotInDynamicArray ; nextPutAll: '. ' ] 
						"here there is something wrong since we should also be able to put a space in front" ].
				self visitNode: each ] ]
		ifFalse: [ statements size > 1
				ifTrue: [ self
						indentAround: [ 
							"I do not get why we do not have a property to decide if we emit or not the line" 
							"with the introduction of formatArrayBody: we may remove formatSingleArrayElement"
							self isAtLineStart ifFalse: [ self newLine ].
							self formatArrayBody: anArrayNode ] ]
				ifFalse: [ self formatSingleArrayElement: statements first ] ].
	codeStream nextPutAll: self spacesInsideArray
]

{ #category : 'private - formatting' }
EFFormatter >> formatArrayBody: aSequenceNode [
	| statements |
	statements := aSequenceNode statements.
	statements isEmpty
		ifTrue: [ ^ self ].
	statements withIndexDo: [:statement :i | 
		self visitNode: statement.
		i < statements size
			ifTrue: [ codeStream nextPutAll: self spacesBeforeDotInDynamicArray ; nextPut: $. ].
		self formatStatementCommentsFor: statement.
		i < statements size
			ifTrue: [ self addNewLinesBeforeStatementStartingAt: (statements at: i + 1) start ] ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatBlock2: aBlockNode [
 
	"This is a change to speed up and avoid the use of willBeMultiline: 
	Now it breaks many tests and we should investigate why
	For example 
	
	we obtain
		hkjhjkh 
			ifTrue: [ self foo
				 ]
	
	and not 
		hkjhjkh 
			ifTrue: [ self foo ]
	"

	| doesFirstStatementFit |
	codeStream nextPutAll: self spacesInsideBlocksString.
	self formatBlockArgumentsFor: aBlockNode.
	self formatBlockCommentFor: aBlockNode.
	
	doesFirstStatementFit := self isLineTooLongWithNode: aBlockNode body statements first.
	
	((self shouldPassNewLineAfterHeadOfBlock: aBlockNode)
		and: [ (aBlockNode body statements size > 1) or: [ doesFirstStatementFit ] ])
					ifTrue: [ self newLine ].
  
	self visitSequenceNode: aBlockNode body.
	
	(self lineUpBlockBrackets and: [ (aBlockNode body statements size > 1) 
													or: [ doesFirstStatementFit ] ])
		ifTrue: [ self newLine ]
		ifFalse: [ codeStream nextPutAll: self spacesInsideBlocksString ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatBlock: aBlockNode [
	" see formatBlock2: for a possible alternate and faster definition."

	| isMultiline |
	isMultiline := self isMultilineBlock: aBlockNode.
	self indentAround: [
			(self isEmptyBlock: aBlockNode) ifFalse: [ codeStream nextPutAll: self spacesInsideBlocksString ].

			self formatBlockArgumentsFor: aBlockNode.
			self formatBlockCommentFor: aBlockNode.

			((isMultiline or: [ self isLineTooLongWithNode: aBlockNode body ]) and: [ self shouldPassNewLineAfterHeadOfBlock: aBlockNode ])
				ifTrue: [ self isAtLineStart ifFalse: [ self newLine ] ].

			self visitSequenceNode: aBlockNode body.

			(self lineUpBlockBrackets and: [ isMultiline ])
				ifTrue: [ self newLine ]
				ifFalse: [ codeStream nextPutAll: self spacesInsideBlocksString ] ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatBlockArgumentsFor: aBlockNode [

	| onAnotherLine args |
	args := aBlockNode arguments.
	args isEmpty ifTrue: [ ^ self ].
	onAnotherLine := self areArgumentsTooLong: args.
	args do: [ :each |
		onAnotherLine ifTrue: [ self newLine ].
		each isParseError ifFalse: [ codeStream nextPut: $: ].
		each acceptVisitor: self.
		self formatCommentsFor: each.
		self space ].
	codeStream nextPutAll: '| '
]

{ #category : 'private - formatting' }
EFFormatter >> formatBlockCommentFor: aBlockNode [

	| comments |
	comments := self commentsInside: aBlockNode.
	comments ifEmpty: [ ^ self ].
	self formatComments: comments.
	(self isNonEmptySingleLineBlock: aBlockNode) ifTrue: [ self space ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatCascadedMessage: aMessageNode [

	self formatCommentsBeforeSelectorOf: aMessageNode.
	self
		formatSelectorAndArguments: aMessageNode
		firstSeparator: [  ]
		restSeparator: ((self isMultiLineMessage: aMessageNode)
				 ifTrue: [ [ self newLine ] ]
				 ifFalse: [ [ self space ] ]).
	self formatCommentsAfter: aMessageNode
]

{ #category : 'private - formatting' }
EFFormatter >> formatComment: aComment [

	self placeComment: aComment around: [ self basicFormatCommentFor: aComment ]
]

{ #category : 'accessing' }
EFFormatter >> formatCommentCloseToStatements [
	^ context formatCommentCloseToStatements
]

{ #category : 'accessing' }
EFFormatter >> formatCommentCloseToStatements: aBoolean [
	context formatCommentCloseToStatements: aBoolean
]

{ #category : 'private - formatting' }
EFFormatter >> formatComments: aCollection [

	aCollection do: [ :each | self formatComment: each ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatCommentsAfter: aNode [
	"The comments after the last node of a statement are written with the statement, see formatStatementCommentsFor:."

	(self formatCommentCloseToStatements and: [ self endsStatement: aNode ]) ifTrue: [ ^ self ].
	self formatComments: (self commentsAfter: aNode)
]

{ #category : 'private - formatting' }
EFFormatter >> formatCommentsBefore: aNode [

	| comments |
	comments := self commentsBefore: aNode.
	comments ifEmpty: [ ^ self ].
	self
		formatComments: comments;
		space
]

{ #category : 'private - formatting' }
EFFormatter >> formatCommentsBeforeSelectorOf: aCascadedMessage [

	| comments |
	comments := (self commentsInside: aCascadedMessage) copyWithoutAll: (self commentsOnSemicolonLineBefore: aCascadedMessage).
	comments ifEmpty: [ ^ self ].
	self
		formatComments: comments;
		space
]

{ #category : 'private - formatting' }
EFFormatter >> formatCommentsFor: aNode [

	self formatComments: aNode comments
]

{ #category : 'private - formatting' }
EFFormatter >> formatLiteralArrayBody: aLiteralArrayNode [

	| comments elements |
	comments := self commentsInLiteralArray: aLiteralArrayNode.
	elements := aLiteralArrayNode contents.
	elements ifEmpty: [ ^ self formatComments: comments ].
	(comments select: [ :each | each start < elements first start ]) ifNotEmpty: [ :firstComments |
		self
			formatComments: firstComments;
			space ].
	elements doWithIndex: [ :each :index |
		index > 1 ifTrue: [
			(self isLineTooLongWithNode: each)
				ifTrue: [ self newLine ]
				ifFalse: [ self space ] ].
		self visitNode: each.
		self formatComments: (comments select: [ :comment |
				 comment start > each start and: [ index = elements size or: [ comment start < (elements at: index + 1) start ] ] ]) ]
]

{ #category : 'private' }
EFFormatter >> formatMessageNode: aMessageNode [
  ^String streamContents: [:messageStream |  self with: aMessageNode selectorParts and: aMessageNode arguments do: [:selector :arg |  messageStream
                 nextPutAll: selector;
                 space;
                 nextPutAll: (self formattedSourceFor: arg) ] separatedBy: [ messageStream space ] ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatMethodBodyFor: aMethodNode [

	self indentAround: [
		self newLines: ((self commentsBeforePragmasOf: aMethodNode)
				 ifEmpty: [ self numberOfNewLinesAfterMethodSignature ]
				 ifNotEmpty: [ self numberOfNewLinesAfterMethodSignatureWithMethodComment ]).
		self formatMethodComments: (self commentsBeforePragmasOf: aMethodNode).
		self formatPragmasFor: aMethodNode.
		self visitNode: aMethodNode body ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatMethodComments: aCollection [

	aCollection do: [ :each |
		self useBasicCommentFormat
			ifTrue: [ self basicFormatCommentFor: each ]
			ifFalse: [ self resizeCommentFor: each startingAt: 0 ].
		self newLines: self numberOfNewLinesAfterMethodComment ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatMethodPatternFor: aMethodNode [
	aMethodNode arguments isEmpty
		ifTrue: [ codeStream nextPutAll: aMethodNode selector ]
		ifFalse: [ 
			(self needsMethodSignatureOnMultipleLinesFor: aMethodNode)
				ifTrue: [ self privateFormatMethodPatternMultiLineFor: aMethodNode ]
				ifFalse: [ self privateFormatMethodPatternMonoLineFor: aMethodNode ] ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatPragmasFor: aMethodNode [
	"The comments on the line of a pragma stay there, the others are written as the method comment."

	aMethodNode pragmas doWithIndex: [ :each :index |
		| comments sameLineComments |
		each acceptVisitor: self.
		comments := self commentsAfterPragmaAt: index of: aMethodNode.
		sameLineComments := comments copyFrom: 1 to: (comments
				                    detectIndex: [ :comment | (self newLinesBeforeStartingAt: comment start) > 0 ]
				                    ifNone: [ comments size + 1 ]) - 1.
		self
			formatComments: sameLineComments;
			newLine;
			formatMethodComments: (comments allButFirst: sameLineComments size) ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatSelectorAndArguments: aMessageNode [
	"We are formatting a message and here we are about to format the message selector and its arguments."

	| isMultilineMessage multilineArgumentBeforeAnotherArgument |
	
	"we should not format methods performing #ffiCall:"
	
	(doNotFormatMessageSelectors includes: aMessageNode selector) 
		ifTrue: [ mustSkip := true. ^ self ].
	
	multilineArgumentBeforeAnotherArgument := self
		                                          messageHasMultilineArgumentBeforeAnotherArgument:
		                                          aMessageNode.
	isMultilineMessage := (self isMultiLineMessage: aMessageNode) or: [
		                      multilineArgumentBeforeAnotherArgument ].
	self
		indent: (self indentsForSelectorOf: aMessageNode isMultiline: isMultilineMessage)
		around: [
			self
				formatSelectorAndArguments: aMessageNode
				firstSeparator:
					(((self firstSeparatorShouldNotPassLine: aMessageNode) and: [
						  multilineArgumentBeforeAnotherArgument not ])
						 ifTrue: [ self space ]
						 ifFalse: [
							 isMultilineMessage
								 ifTrue: [ [ self newLine ] ]
								 ifFalse: [ [ self space ] ] ])
				restSeparator: (isMultilineMessage
						 ifTrue: [ [ self newLine ] ]
						 ifFalse: [ [ self space ] ]) ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatSelectorAndArguments: aMessageNode firstSeparator: firstBlock restSeparator: restBlock [
  | separatorBlock i |
  i := 0.
  separatorBlock := firstBlock.
  aMessageNode isUnary ifTrue: [ self indentAround: [ self handleLineForSelector: aMessageNode selector withSeparatorBlock: separatorBlock.
              codeStream nextPutAll: aMessageNode selector asString ] ] ifFalse: [ aMessageNode selectorParts with: aMessageNode arguments do: [:selector :argument |  i := i + 1.
              self handleLineForSelector: selector withSeparatorBlock: separatorBlock.
              separatorBlock := restBlock.
              self indent: ((((self willBeMultiline: argument) and: [ i < aMessageNode selectorParts size or: [ self newLineBefore ] ]) or: [ self isInCascadeNode ]) ifTrue: [ 1 ] ifFalse: [ 0 ]) around: [ codeStream nextPutAll: selector.
                    self handleLineForArgument: argument ].
              ((self willBeMultiline: argument) and: [ i < aMessageNode selectorParts size ]) ifTrue: [ separatorBlock := self newLine ] ] ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatSemicolonBefore: aCascadedMessage [

	codeStream nextPut: $;.
	self formatComments: (self commentsOnSemicolonLineBefore: aCascadedMessage).
	self newLineAfterCascade
		ifTrue: [ self newLine ]
		ifFalse: [ self space ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatSequenceNodeStatementsFor: aSequenceNode [
	| statements |
	statements := aSequenceNode statements.
	statements isEmpty
		ifTrue: [ ^ self ].
	statements withIndexDo: [:statement :i | 
		self visitNode: statement.
		(i < statements size
			or: [ 
				aSequenceNode parent
					ifNil: [ self periodAtEndOfBlock or:[ self periodAtEndOfMethod ] ]
					ifNotNil: [ :parent | 
						parent isBlock
							ifTrue: [ self periodAtEndOfBlock ]
							ifFalse: [ self periodAtEndOfMethod ] ] ])
			ifTrue: [ codeStream nextPut: $. ].
		self formatStatementCommentsFor: statement.
		i < statements size
			ifTrue: [ self addNewLinesBeforeStatementStartingAt: (statements at: i + 1) start ] ]
]

{ #category : 'private - formatting' }
EFFormatter >> formatSingleArrayElement: aNode [ 
	"Imagine that you have {1 factorial}, you do not want an ending period. This method is only invoked on the last array element."
	
	self visitNode: aNode.
	self formatStatementCommentsFor: aNode
]

{ #category : 'private - formatting' }
EFFormatter >> formatStatementCommentsFor: aStatementNode [
	"The settings about statements, not the comments, decide where the next statement starts."

	self formatCommentCloseToStatements ifFalse: [ ^ self ].
	(self commentsEndingStatement: aStatementNode) do: [ :each |
		self placeComment: each around: [
			self useBasicCommentFormat
				ifTrue: [ self basicFormatCommentFor: each ]
				ifFalse: [ self resizeCommentFor: each startingAt: self currentLineLength ] ] ].
	isLineEndedByComment := false
]

{ #category : 'private' }
EFFormatter >> formatTemporariesFor: aSequenceNode [
	aSequenceNode hasTemporaries
		ifFalse: [ ^ self ].
	self
		bracketWith: '|'
		around:
			[ 
			self space.
			aSequenceNode temporaries
				do:
					[ :each | 
					self visitNode: each.
					self formatCommentCloseToStatements
						ifTrue: [ self formatStatementCommentsFor: each ].
					self space ] ].
	self newLines: self numberOfNewLinesAfterTemporaries
]

{ #category : 'private - formatting' }
EFFormatter >> formatWithoutCommentsAround: aNode [
	"Answer the code of aNode without the comments that are before or after it: they have no influence on the layout chosen for aNode."

	self startFormatting: aNode.
	self visitNodeInParentheses: aNode.
	mustSkip ifTrue: [ ^ originalSource ].
	^ codeStream contents
]

{ #category : 'private' }
EFFormatter >> formattedSourceFor: aNode [

	^ lookAheadCode at: aNode ifAbsentPut: [ 
		  self class new
			indent: self indent;
			lineIndent: self lineIndent;
			installNewContext: context;
			lookAheadCode: lookAheadCode;
			formatWithoutCommentsAround: aNode ]
]

{ #category : 'private' }
EFFormatter >> handleLineForArgument: anArgument [
  | isLineTooLong |
  isLineTooLong := self isLineTooLongWithNode: anArgument.
  anArgument isBlock ifTrue: [ ((self willBeMultiline: anArgument) and: [ self keepBlockInMessage not ]) ifTrue: [ self newLine ] ifFalse: [ self space ] ] ifFalse: [ (self isInCascadeNode and: [ isLineTooLong ]) ifTrue: [ self newLine ] ifFalse: [ isLineTooLong ifTrue: [ self newLine ] ifFalse: [ self space ] ] ].
  self visitNode: anArgument
]

{ #category : 'private' }
EFFormatter >> handleLineForSelector: selector withSeparatorBlock: aBlock [
	(self isLineTooLongWithString: selector asString)
		ifTrue: [ self newLine ]
		ifFalse: [ aBlock value ]
]

{ #category : 'private' }
EFFormatter >> hasAMultiLineMessageArgument: anArgumentsCollection [
  ^anArgumentsCollection anySatisfy: [:each |  self isInCascadeNode ifTrue: [ self indent: 0 around: [ self willBeMultiline: each ] ] ifFalse: [ self indent: self indentsForKeywords + 1 around: [ self willBeMultiline: each ] ] ]
]

{ #category : 'testing' }
EFFormatter >> hasCommentBetweenArguments: aMessageNode [

	| arguments |
	arguments := aMessageNode arguments.
	arguments size > 1 ifFalse: [ ^ false ].
	^ (arguments allButLast anySatisfy: [ :each | (self commentsEndingStatement: each) isNotEmpty ]) or: [
		  arguments allButFirst anySatisfy: [ :each | (self commentsBefore: each) isNotEmpty ] ]
]

{ #category : 'private - comments' }
EFFormatter >> havePositions: aCollectionOfPragmas [
	"The pragmas added by a program have no position in the original source."

	^ (aCollectionOfPragmas allSatisfy: [ :each | each start > 0 ]) and: [ aCollectionOfPragmas isSortedBy: [ :a :b | a start <= b start ] ]
]

{ #category : 'private' }
EFFormatter >> headOfBlockNotEmpty: aBlockNode [

	^ aBlockNode arguments isNotEmpty or: [aBlockNode comments isNotEmpty]
]

{ #category : 'accessing' }
EFFormatter >> indent [
	^ indent
]

{ #category : 'accessing' }
EFFormatter >> indent: anInteger [

	indent := anInteger
]

{ #category : 'private' }
EFFormatter >> indent: anInteger around: aBlock [
	"Indent the lines started in aBlock by anInteger levels from the line being written, not from the enclosing constructs.
	Constructs that open on the same line, such as a keyword message and its block argument, share their levels, so a line is never indented more than anInteger levels deeper than the line its construct starts on."

	| previousIndent |
	previousIndent := indent.
	indent := indent < lineIndent
		ifTrue: [ indent + anInteger ]
		ifFalse: [ indent max: lineIndent + anInteger ].
	^ aBlock ensure: [ indent := previousIndent ]
]

{ #category : 'private' }
EFFormatter >> indentAround: aBlock [ 
	self indent: 1 around: aBlock
]

{ #category : 'accessing' }
EFFormatter >> indentExtraSpaces [
	^ context indentExtraSpaces
]

{ #category : 'accessing' }
EFFormatter >> indentExtraSpaces: anInteger [
	context indentExtraSpaces: anInteger
]

{ #category : 'private' }
EFFormatter >> indentExtraSpaces: anInteger around: aBlock [
	| previousIndentExtraSpacesSize |
	previousIndentExtraSpacesSize := self indentExtraSpaces size.
	self indentExtraSpaces: anInteger + previousIndentExtraSpacesSize.
	aBlock
		ensure: [ self indentExtraSpaces: previousIndentExtraSpacesSize ]
]

{ #category : 'accessing' }
EFFormatter >> indentString [
	^ context indentString
]

{ #category : 'accessing' }
EFFormatter >> indentStyle [
	^ context indentStyle
]

{ #category : 'accessing' }
EFFormatter >> indentStyle: aSymbole [
	context indentStyle: aSymbole
]

{ #category : 'accessing' }
EFFormatter >> indentTimesRepeat: anInteger [
	
	anInteger timesRepeat: 
			[ codeStream nextPutAll: self indentString ].
	codeStream nextPutAll: self indentExtraSpaces
]

{ #category : 'accessing' }
EFFormatter >> indentsForKeywords [
	^ context indentsForKeywords
]

{ #category : 'accessing' }
EFFormatter >> indentsForKeywords: anInteger [
	context indentsForKeywords: anInteger
]

{ #category : 'private' }
EFFormatter >> indentsForSelectorOf: aMessageNode isMultiline: isMultiline [
	"Answer how many levels the lines after the receiver of aMessageNode are indented."

	"After a comment ending the line of the receiver, the selector starts a new line."
	isLineEndedByComment ifTrue: [ ^ self indentsForKeywords ].
	aMessageNode isKeyword ifTrue: [
		^ (isMultiline or: [ self hasAMultiLineMessageArgument: aMessageNode arguments ])
			  ifTrue: [ self indentsForKeywords ]
			  ifFalse: [ 0 ] ].
	^ (isMultiline and: [ aMessageNode isBinary and: [ self startsStatement: aMessageNode ] ])
		  ifTrue: [ 1 ]
		  ifFalse: [ 0 ]
]

{ #category : 'initialization' }
EFFormatter >> initialize [

	super initialize.
	"if at any level the formatter can locally decide to drop the formatting
	it should set mustSkip to true and the formatter will return the original source code."
	mustSkip := false.

	"a list of method selectors that we do not format. Not that this is different from message selectors"	
	doNotFormatMethodSelectors := OrderedCollection new.
	self addToUnformattedMethodSelectors:
		#( methodSelectorAndArgumentNames ).
	doNotFormatMessageSelectors :=	OrderedCollection new. 
	self addToUnformattedMessageSelectors: #(ffiCall: ffiCallSafely:options:).	
	lineStart := 0.
	self indent: 0.
	self isInCascadeNode: false.
	self initializeCodeStream.
	context := DefaultPrettyPrintContext.
	self initializeTemporaryLookAheadCode
]

{ #category : 'initialization' }
EFFormatter >> initializeCodeStream [

	codeStream := ReadWriteStream on: (String new: 256).
	lineCodeStart := 0.
	isLineEndedByComment := false
]

{ #category : 'initialization' }
EFFormatter >> initializeTemporaryLookAheadCode [

	lookAheadCode := IdentityDictionary new
	"this is strange because using an identity should normally produce more entries in the cache
	since each node is a different object. 
	However on simple methods it is still faster than using a Dictionary."
]

{ #category : 'public interface' }
EFFormatter >> installNewContext: aContext [
	
	context := aContext
]

{ #category : 'testing' }
EFFormatter >> isArgument: aNode [

	^ aNode parent isNotNil and: [ aNode parent isMessage and: [ aNode parent receiver ~~ aNode ] ]
]

{ #category : 'private' }
EFFormatter >> isAtLineStart [
	"Answer whether only the indentation is written on the current line."

	^ codeStream position = lineCodeStart
]

{ #category : 'private - comments' }
EFFormatter >> isComment: aComment beforeParenthesesAround: aNode [
	"Answer whether aComment is before a parenthesis opened for an expression that starts with aNode.
	The messages of a cascade share their receiver, whose parent is any of them."

	| parent |
	parent := aNode parent ifNil: [ ^ false ].
	(parent isCascade or: [ (self firstPartOf: parent) == aNode ]) ifFalse: [ ^ false ].
	^ ((self needsParenthesisFor: parent) and: [ aComment start < parent start ]) or: [ self isComment: aComment beforeParenthesesAround: parent ]
]

{ #category : 'private - formatting' }
EFFormatter >> isEmptyBlock: aBlockNode [

	^ aBlockNode arguments isEmpty and: [ aBlockNode body statements isEmpty and: [ (self commentsInside: aBlockNode) isEmpty ] ]
]

{ #category : 'private' }
EFFormatter >> isFollowedByNewLine: aComment [
	"Answer whether aComment ends its line in the original source."

	| index |
	(originalSource isNil or: [ aComment stop isNil ]) ifTrue: [ ^ false ].
	index := aComment stop + 1.
	[ index <= originalSource size and: [ (originalSource at: index) = Character space or: [ (originalSource at: index) = Character tab ] ] ]
		whileTrue: [ index := index + 1 ].
	^ index <= originalSource size and: [ (originalSource at: index) isSeparator ]
]

{ #category : 'testing' }
EFFormatter >> isInCascadeNode [
	^ isInCascadeNode
]

{ #category : 'accessing' }
EFFormatter >> isInCascadeNode: aBoolean [
	isInCascadeNode := aBoolean
]

{ #category : 'private' }
EFFormatter >> isLineTooLongWithNewCharacters: aNumber [
	"Is the length of the current line + the length of the first fragment of code until a new line is >= the max line length"
	
	^ self currentLineLength + aNumber >= self maxLineLength
]

{ #category : 'private' }
EFFormatter >> isLineTooLongWithNode: aNode [
  ^self isLineTooLongWithString: (self formattedSourceFor: aNode)
]

{ #category : 'private' }
EFFormatter >> isLineTooLongWithString: aString [
	"Is the length of the current line + the length of the first fragment of code until a new line is >= the max line length"
	
	^ self currentLineLength + (aString indexOfAnyOf: CharacterSet crlf ifAbsent: [ aString size ])
		>= self maxLineLength
]

{ #category : 'private' }
EFFormatter >> isMultiLineMessage: aMessageNode [
	
	(self multiLineMessages includes: aMessageNode selector asString)
		ifTrue: [ ^ true ].
	(self oneLineMessages includes: aMessageNode selector asString)
		ifTrue: [ ^ false ].
	self numberOfArgumentsForMultiLine <= aMessageNode arguments size
		ifTrue: [ ^ true ].
	(self hasCommentBetweenArguments: aMessageNode)
		ifTrue: [ ^ true ].
	aMessageNode isUnary
		ifTrue: [ ^ self isLineTooLongWithString: aMessageNode selector asString ].
	^ self isLineTooLongWithString: (self formatMessageNode: aMessageNode) contents
]

{ #category : 'private' }
EFFormatter >> isMultilineBlock: aBlockNode [
	"A block is on several lines when its body is or when a comment of its head is alone on its line or ends its line."

	(self willBeMultiline: aBlockNode body) ifTrue: [ ^ true ].
	aBlockNode body statements ifEmpty: [ ^ false ].
	^ (self commentsInside: aBlockNode) anySatisfy: [ :each |
		  ((self newLinesBeforeStartingAt: each start) > 0 or: [ self isFollowedByNewLine: each ]) and: [ self retainBlankLinesBeforeComments ] ]
]

{ #category : 'private' }
EFFormatter >> isNonEmptySingleLineBlock: aBlockNode [

	^ ((self isMultilineBlock: aBlockNode) or: [ aBlockNode body statements isEmpty ]) not
]

{ #category : 'accessing' }
EFFormatter >> keepBlockInMessage [
	"Return a boolean for 
		1 to: 4 do: [ :i | 
			
	vs. 
	
		1 to: 4 do: 
			[ :i |"
			
	^ context keepBlockInMessage
]

{ #category : 'accessing' }
EFFormatter >> keepBlockInMessage: aBoolean [
	context keepBlockInMessage: aBoolean
]

{ #category : 'private - comments' }
EFFormatter >> lastPartOf: aNode [
	"Answer the node that ends the code of aNode, nil when it is not another node."

	aNode isMessage ifTrue: [ ^ aNode arguments ifEmpty: [ nil ] ifNotEmpty: [ :arguments | arguments last ] ].
	aNode isCascade ifTrue: [ ^ aNode messages last ].
	(aNode isAssignment or: [ aNode isReturn ]) ifTrue: [ ^ aNode value ].
	^ nil
]

{ #category : 'accessing' }
EFFormatter >> lineIndent [

	^ lineIndent
]

{ #category : 'accessing' }
EFFormatter >> lineIndent: anInteger [

	lineIndent := anInteger
]

{ #category : 'accessing' }
EFFormatter >> lineStart [
	^ lineStart
]

{ #category : 'accessing' }
EFFormatter >> lineStart: anObject [
	lineStart := anObject
]

{ #category : 'accessing' }
EFFormatter >> lineUpBlockBrackets [
	"Return whether a new line should be added before closing a multiline block.
	1 to: 4 do: [ Transcript
		show: i;
		cr
	]
	"
	^ context lineUpBlockBrackets
]

{ #category : 'accessing' }
EFFormatter >> lineUpBlockBrackets: aBoolean [
	context lineUpBlockBrackets: aBoolean
]

{ #category : 'accessing' }
EFFormatter >> lookAheadCode [
	^ lookAheadCode
]

{ #category : 'accessing' }
EFFormatter >> lookAheadCode: anObject [
	lookAheadCode := anObject
]

{ #category : 'accessing' }
EFFormatter >> maxLineLength [
	^ context maxLineLength
]

{ #category : 'accessing' }
EFFormatter >> maxLineLength: anInteger [
	context maxLineLength: anInteger
]

{ #category : 'private' }
EFFormatter >> messageHasMultilineArgumentBeforeAnotherArgument: aMessageNode [
  aMessageNode arguments doWithIndex: [:each :i |  (self willBeMultiline: each) ifTrue: [ ^i < aMessageNode arguments size ] ].
  ^false
]

{ #category : 'accessing' }
EFFormatter >> methodSignatureOnMultipleLines [
	^ context methodSignatureOnMultipleLines
]

{ #category : 'accessing' }
EFFormatter >> methodSignatureOnMultipleLines: aBoolean [
	context methodSignatureOnMultipleLines: aBoolean
]

{ #category : 'accessing' }
EFFormatter >> minimumNewLinesBetweenStatements [
	^ context minimumNewLinesBetweenStatements
]

{ #category : 'accessing' }
EFFormatter >> minimumNewLinesBetweenStatements: anInteger [
	context minimumNewLinesBetweenStatements: anInteger
]

{ #category : 'accessing' }
EFFormatter >> multiLineMessages [
	^ context multiLineMessages
]

{ #category : 'accessing' }
EFFormatter >> multiLineMessages: aString [
	context multiLineMessages: aString
]

{ #category : 'private' }
EFFormatter >> needsMethodSignatureOnMultipleLinesFor: aMethodNode [
	| cpt |
	cpt := 0.
	^ self methodSignatureOnMultipleLines
		ifTrue: [ aMethodNode selectorParts
				with: aMethodNode arguments
				do: [ :key :arg | key size + arg name size > self selectorAndArgumentCombinedMaxSize ifTrue: [ cpt := cpt + 1 ] ].
			cpt > 1 ]
		ifFalse: [ false ]
]

{ #category : 'private' }
EFFormatter >> needsParenthesisFor: aNode [
	| parent grandparent |
	aNode ifNil: [ ^ false ].
	aNode isValue
		ifFalse: [ ^ false ].
	aNode isParseError
		ifTrue: [ ^ aNode hasParentheses ].
	parent := aNode parent ifNil: [ ^ false ].
	(aNode isMessage
		and: [ parent isMessage
				and: [ parent receiver == aNode and: [ aNode selector isUnary not ] ] ])
		ifTrue: [ grandparent := parent parent.
			(grandparent isNotNil and: [ grandparent isCascade ])
				ifTrue: [ ^ true ] ].
	aNode precedence < parent precedence
		ifTrue: [ ^ false ].
	(aNode isAssignment and: [ parent isAssignment ])
		ifTrue: [ ^ false ].
	(aNode isAssignment and: [ aNode isCascade ])
		ifTrue: [ ^ true ].
	aNode precedence = 0
		ifTrue: [ ^ false ].
	aNode isMessage
		ifFalse: [ ^ true ].
	aNode isUnary
		ifTrue: [ ^ false ].
	aNode isKeyword
		ifTrue: [ ^ true ].
	(parent isMessage and: [ parent receiver == aNode ])
		ifFalse: [ ^ true ].
	aNode precedence = parent precedence
		ifFalse: [ ^ true ].
	^ false
]

{ #category : 'private' }
EFFormatter >> newLine [
	self newLines: 1
]

{ #category : 'accessing' }
EFFormatter >> newLineAfterCascade [
	^ context newLineAfterCascade
]

{ #category : 'accessing' }
EFFormatter >> newLineAfterCascade: aBoolean [
	context newLineAfterCascade: aBoolean
]

{ #category : 'private' }
EFFormatter >> newLineBefore [
	"predicate which return true if there where a newLine in the code stream just before the current position"

	| currentIndentationString |
	currentIndentationString := WriteStream on: (String new: self maxLineLength).
	1 to: self indent do: [ :i | 
		currentIndentationString nextPutAll: self indentString ].
	currentIndentationString nextPutAll: self indentExtraSpaces.
	^ self codeStream contents lines last = currentIndentationString contents
]

{ #category : 'accessing' }
EFFormatter >> newLineBeforeFirstCascade [
	^ context newLineBeforeFirstCascade
]

{ #category : 'accessing' }
EFFormatter >> newLineBeforeFirstCascade: aBoolean [
	context newLineBeforeFirstCascade: aBoolean
]

{ #category : 'accessing' }
EFFormatter >> newLineBeforeFirstKeyword [
	^ context newLineBeforeFirstKeyword
]

{ #category : 'accessing' }
EFFormatter >> newLineBeforeFirstKeyword: aBoolean [
	context newLineBeforeFirstKeyword: aBoolean
]

{ #category : 'private' }
EFFormatter >> newLines: anInteger [
	"Add a number of new lines and in addition store the position of the latest new lines in the stream so that latter we can compute the current line length."

	anInteger > 0 ifTrue: [
		self cleanSpacesAtTheEnd.
		isLineEndedByComment := false ].
	anInteger timesRepeat: [ codeStream newLine ].
	lineStart := codeStream position.
	lineIndent := self indent.
	self indentTimesRepeat: self indent.
	lineCodeStart := codeStream position
]

{ #category : 'private' }
EFFormatter >> newLinesBeforeStartingAt: anIndex [
	| count cr lf index char |
	originalSource ifNil: [ ^ 0 ].
	(anIndex isNil or: [ anIndex > originalSource size ])
		ifTrue: [ ^ 0 ].
	cr := Character value: 13.
	lf := Character value: 10.
	count := 0.
	index := anIndex - 1.
	[ index > 0 and: [ (char := originalSource at: index) isSeparator ] ]
		whileTrue: [ 
			char == lf
				ifTrue: [ 
					count := count + 1.
					(originalSource at: (index - 1 max: 1)) == cr
						ifTrue: [ index := index - 1 ] ].
			char == cr
				ifTrue: [ count := count + 1 ].
			index := index - 1 ].
	^ count
]

{ #category : 'accessing' }
EFFormatter >> numberOfArgumentsForMultiLine [
	^ context numberOfArgumentsForMultiLine
]

{ #category : 'accessing' }
EFFormatter >> numberOfArgumentsForMultiLine: anInteger [
	context numberOfArgumentsForMultiLine: anInteger
]

{ #category : 'accessing' }
EFFormatter >> numberOfNewLinesAfterMethodComment [
	^ context numberOfNewLinesAfterMethodComment
]

{ #category : 'accessing' }
EFFormatter >> numberOfNewLinesAfterMethodComment: anInteger [
	context numberOfNewLinesAfterMethodComment: anInteger
]

{ #category : 'accessing' }
EFFormatter >> numberOfNewLinesAfterMethodSignature [
	^ context numberOfNewLinesAfterMethodSignature
]

{ #category : 'accessing' }
EFFormatter >> numberOfNewLinesAfterMethodSignature: anInteger [
	context numberOfNewLinesAfterMethodSignature: anInteger
]

{ #category : 'accessing' }
EFFormatter >> numberOfNewLinesAfterMethodSignatureWithMethodComment [
	^ context numberOfNewLinesAfterMethodSignatureWithMethodComment
]

{ #category : 'accessing' }
EFFormatter >> numberOfNewLinesAfterMethodSignatureWithMethodComment: anInteger [
	context numberOfNewLinesAfterMethodSignatureWithMethodComment: anInteger
]

{ #category : 'accessing' }
EFFormatter >> numberOfNewLinesAfterTemporaries [
	^ context numberOfNewLinesAfterTemporaries
]

{ #category : 'accessing' }
EFFormatter >> numberOfNewLinesAfterTemporaries: anInteger [
	context numberOfNewLinesAfterTemporaries: anInteger
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesAfterCaretSymbolInReturn [
	^ context numberOfSpacesAfterCaretSymbolInReturn
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesAfterCaretSymbolInReturn: anInteger [
	context numberOfSpacesAfterCaretSymbolInReturn: anInteger
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesInIndent [
	^ context numberOfSpacesInIndent
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesInIndent: anInteger [
	context numberOfSpacesInIndent: anInteger
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesInsideArray [
	^ context numberOfSpacesInsideArray
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesInsideArray: anInteger [
	context numberOfSpacesInsideArray: anInteger
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesInsideBlock [
	^ context numberOfSpacesInsideBlock
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesInsideBlock: anInteger [
	context numberOfSpacesInsideBlock: anInteger
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesInsideParentheses [
	^ context numberOfSpacesInsideParentheses
]

{ #category : 'accessing' }
EFFormatter >> numberOfSpacesInsideParentheses: anInteger [
	context numberOfSpacesInsideParentheses: anInteger
]

{ #category : 'accessing' }
EFFormatter >> oneLineMessages [
	^ context oneLineMessages
]

{ #category : 'accessing' }
EFFormatter >> oneLineMessages: aString [
	context oneLineMessages: aString
]

{ #category : 'accessing' }
EFFormatter >> periodAtEndOfBlock [
	^ context periodAtEndOfBlock
]

{ #category : 'accessing' }
EFFormatter >> periodAtEndOfBlock: aBoolean [
	context periodAtEndOfBlock: aBoolean
]

{ #category : 'accessing' }
EFFormatter >> periodAtEndOfMethod [
	^ context periodAtEndOfMethod
]

{ #category : 'accessing' }
EFFormatter >> periodAtEndOfMethod: aBoolean [
	context periodAtEndOfMethod: aBoolean
]

{ #category : 'private - formatting' }
EFFormatter >> placeComment: aComment around: aBlock [
	"Evaluate aBlock, that writes aComment, where aComment is in the original source: on its own line or after the code that precedes it."

	self isAtLineStart ifFalse: [
		| count |
		count := self newLinesBeforeStartingAt: aComment start.
		(count > 0 and: [ self retainBlankLinesBeforeComments ])
			ifTrue: [ self newLines: count ]
			ifFalse: [ (' (' includes: codeStream peekLast) ifFalse: [ self space ] ] ].
	aBlock value.
	isLineEndedByComment := (self isFollowedByNewLine: aComment) and: [ self retainBlankLinesBeforeComments ]
]

{ #category : 'private - comments' }
EFFormatter >> placesItsComments: aNode [
	"Answer whether the method formatting aNode writes the comments that are inside it."

	^ aNode isMethod or: [ aNode isSequence or: [ aNode isBlock or: [ aNode isDynamicArray or: [ aNode isLiteralArray ] ] ] ]
]

{ #category : 'private' }
EFFormatter >> pragmaArgumentNeedsSeparator: anArgumentNode [
	^ anArgumentNode value isSymbol and: [ anArgumentNode value isBinary ]
]

{ #category : 'private' }
EFFormatter >> privateFormatMethodPatternMonoLineFor: aMethodNode [
	self
		with: aMethodNode selectorParts
		and: aMethodNode arguments
		do: [ :key :arg | 
			codeStream nextPutAll: key.
			self space.
			self visitNode: arg ]
		separatedBy: [ self characterSeparatorMethodSignatureFor: aMethodNode ]
]

{ #category : 'private' }
EFFormatter >> privateFormatMethodPatternMultiLineFor: aMethodNode [
	| selectors arguments |
	arguments := aMethodNode arguments.
	selectors := aMethodNode selectorParts.
	codeStream nextPutAll: selectors first.
	self space.
	self visitNode: arguments first.
	self newLine.
	self
		with: selectors allButFirst
		and: arguments allButFirst
		do: [ :key :arg | 
			codeStream nextPutAll: self indentString.
			codeStream nextPutAll: key.
			self space.
			self visitNode: arg ]
		separatedBy: [ self characterSeparatorMethodSignatureFor: aMethodNode].
	self newLine

]

{ #category : 'utilities' }
EFFormatter >> resizeComment: aComment withFirstLineShorterOf: anIndex [
	| cutComment firstLine currentCharPos contents |
	currentCharPos := 1.
	contents := aComment contents escapeCharacter: $".
	firstLine := (contents
		withNoLineLongerThan: self maxLineLength - anIndex) lineNumber: 1.
	[ currentCharPos > firstLine size ]
		whileFalse: [ codeStream nextPut: (firstLine at: currentCharPos).
			currentCharPos := currentCharPos + 1 ].
	currentCharPos > contents size
		ifTrue: [ ^ self ].
	self newLine.
	cutComment := contents allButFirst: currentCharPos.
	self resizeStringDependingOnWindowSizeFor: cutComment
]

{ #category : 'utilities' }
EFFormatter >> resizeCommentFor: aComment startingAt: anIndex [
	codeStream nextPut: $".
	"Hack to keep the right comment in pop up like cmd n, cmd m..."
	self maxLineLength < 50
		ifTrue: [ codeStream nextPutAll: (aComment contents escapeCharacter: $") ]
		ifFalse:
			[ 
			aComment contents
				ifNotEmpty:
					[ 
					(anIndex = 0 or: [ anIndex >= self maxLineLength ])
						ifTrue: [ self resizeStringDependingOnWindowSizeFor: aComment ]
						ifFalse: [ self resizeComment: aComment withFirstLineShorterOf: anIndex ] ] ].
	codeStream nextPut: $"
]

{ #category : 'utilities' }
EFFormatter >> resizeStringDependingOnWindowSizeFor: aComment [
	| resizedComment |
	resizedComment := (aComment contents escapeCharacter: $") withNoLineLongerThan: self maxLineLength.
	resizedComment lineIndicesDo: [ :start :endWithoutDelimiters :end |
		codeStream nextPutAll: (resizedComment copyFrom: start to: end).
		end > endWithoutDelimiters
			ifTrue: [ self indentTimesRepeat: self indent ] ]
]

{ #category : 'accessing' }
EFFormatter >> retainBlankLinesBeforeComments [
	^ context retainBlankLinesBeforeComments
]

{ #category : 'accessing' }
EFFormatter >> retainBlankLinesBeforeComments: aBoolean [
	context retainBlankLinesBeforeComments: aBoolean
]

{ #category : 'accessing' }
EFFormatter >> retainBlankLinesBetweenStatements [
	^ context retainBlankLinesBetweenStatements
]

{ #category : 'accessing' }
EFFormatter >> retainBlankLinesBetweenStatements: aBoolean [
	context retainBlankLinesBetweenStatements: aBoolean
]

{ #category : 'accessing' }
EFFormatter >> selectorAndArgumentCombinedMaxSize [
	^ context selectorAndArgumentCombinedMaxSize
]

{ #category : 'accessing' }
EFFormatter >> selectorAndArgumentCombinedMaxSize: anInteger [
	context selectorAndArgumentCombinedMaxSize: anInteger
]

{ #category : 'private - comments' }
EFFormatter >> selectorStartOf: aMessageNode [

	^ aMessageNode keywordsPositions first
]

{ #category : 'private - formatting' }
EFFormatter >> shouldPassNewLineAfterHeadOfBlock: aBlockNode [
	^  aBlockNode headIsNotEmpty or: [ self keepBlockInMessage ]
]

{ #category : 'private' }
EFFormatter >> space [
	"The code that follows a comment ending its line starts on a new line."

	isLineEndedByComment
		ifTrue: [ self newLine ]
		ifFalse: [ codeStream space ]
]

{ #category : 'accessing' }
EFFormatter >> spacesAfterCaretSymbolInReturnString [
	^ context spacesAfterCaretSymbolInReturnString
]

{ #category : 'accessing' }
EFFormatter >> spacesBeforeDotInDynamicArray [ 
	^ context spacesBeforeDotInDynamicArray
]

{ #category : 'accessing' }
EFFormatter >> spacesInsideArray [
	^ context spacesInsideArray
]

{ #category : 'accessing' }
EFFormatter >> spacesInsideBlocksString [
	^ context spacesInsideBlocksString
]

{ #category : 'accessing' }
EFFormatter >> spacesInsideParenthesesString [
	"Set via numberOfSpacesInsideParentheses: "
	^ context spacesInsideParenthesesString
]

{ #category : 'private - formatting' }
EFFormatter >> startFormatting: aNode [

	self initializeCodeStream.
	lineIndent ifNil: [ lineIndent := indent ].
	originalSource := aNode source
]

{ #category : 'testing' }
EFFormatter >> startsStatement: aMessageNode [
	"Answer whether the text of a statement starts with aMessageNode. Then nothing before it, such as an assignment, a return or a parenthesis, aligns its next lines."

	| node |
	node := aMessageNode.
	[ node parent isNotNil and: [ node parent isMessage and: [ node parent receiver == node ] ] ] whileTrue: [
		(self needsParenthesisFor: node) ifTrue: [ ^ false ].
		node := node parent ].
	^ node parent isNotNil and: [ node parent isSequence ]
]

{ #category : 'accessing' }
EFFormatter >> useBasicCommentFormat [ 
	^ context useBasicCommentFormat
]

{ #category : 'accessing' }
EFFormatter >> useBasicCommentFormat: aBoolean [
	context useBasicCommentFormat: aBoolean
]

{ #category : 'visiting' }
EFFormatter >> visitAnnotationMarkNode: aRBAnnotationValueNode [

	codeStream nextPut: $@
]

{ #category : 'visiting' }
EFFormatter >> visitArrayNode: anArrayNode [

	self bracketWith: '{}' around: [
		self indentAround: [ self formatComments: (self commentsInside: anArrayNode) ].
		self formatArray: anArrayNode ]
]

{ #category : 'visiting' }
EFFormatter >> visitAssignmentNode: anAssignmentNode [
	| var |
	var := anAssignmentNode variable.
	self visitNode: var.
	self space.
	codeStream nextPutAll: ':= '.
	self
		indentExtraSpaces: var name size + ' := ' size
		around: [ self visitNode: anAssignmentNode value ]
]

{ #category : 'visiting' }
EFFormatter >> visitBlockNode: aBlockNode [
	self
		bracketWith: '[]'
		around: [ self formatBlock: aBlockNode ]
]

{ #category : 'visiting' }
EFFormatter >> visitCascadeNode: aCascadeNode [

	self isInCascadeNode: true.
	self visitNode: aCascadeNode receiver.
	self indentAround: [
		self newLineBeforeFirstCascade
			ifTrue: [ self newLine ]
			ifFalse: [ self space ].
		self formatCascadedMessage: aCascadeNode messages first.
		aCascadeNode messages allButFirstDo: [ :each |
			self
				formatSemicolonBefore: each;
				formatCascadedMessage: each ] ].
	self isInCascadeNode: false
]

{ #category : 'visiting' }
EFFormatter >> visitEnglobingErrorNode: aNode [

	aNode isTemporariesError ifTrue: [
		^ self formatTemporariesFor: aNode ].
	aNode value = '' ifFalse: [
		self writeString: aNode value.
		codeStream space ].
	self formatBlockArgumentsFor: aNode.
	aNode children
		do: [ :e | self visitNode: e ]
		separatedBy: [ codeStream space ].
	aNode valueAfter = '' ifFalse: [
		codeStream space.
		self writeString: aNode valueAfter ]
]

{ #category : 'visiting' }
EFFormatter >> visitLiteralArrayNode: aRBArrayLiteralNode [

	| brackets |
	codeStream nextPut: $#.
	brackets := aRBArrayLiteralNode isForByteArray
		            ifTrue: [ '[]' ]
		            ifFalse: [ '()' ].
	self bracketWith: brackets around: [
		self indentExtraSpaces: '#(' size + self numberOfSpacesInsideArray around: [
			codeStream nextPutAll: self spacesInsideArray.
			self formatLiteralArrayBody: aRBArrayLiteralNode.
			codeStream nextPutAll: self spacesInsideArray ] ]
]

{ #category : 'visiting' }
EFFormatter >> visitLiteralNode: aLiteralNode [
		self writeString: aLiteralNode sourceText
]

{ #category : 'visiting' }
EFFormatter >> visitMessageNode: aMessageNode [

	self visitNode: aMessageNode receiver.
	self indentAround: [ self formatComments: (self commentsBeforeSelectorOf: aMessageNode) ].
	self formatSelectorAndArguments: aMessageNode
]

{ #category : 'visiting' }
EFFormatter >> visitMethodNode: aMethodNode [
	"Let us avoid to format the template each time we open a browser"

	(doNotFormatMethodSelectors includes: aMethodNode selector)
		ifTrue: [ mustSkip := true ].
	self formatMethodPatternFor: aMethodNode.
	self formatMethodBodyFor: aMethodNode
]

{ #category : 'visiting' }
EFFormatter >> visitNode: aNode [
	"The comments of aNode are written next to it, except the ones that end a statement."

	| isIndented |
	(aNode isMethod or: [ aNode isSequence ]) ifTrue: [ ^ self visitNodeInParentheses: aNode ].
	(aNode comments isEmpty and: [ (self needsParenthesisFor: aNode) not ]) ifTrue: [ ^ self visitNodeInParentheses: aNode ].
	isIndented := (self isArgument: aNode) and: [ (self commentsBefore: aNode) isNotEmpty ].
	self indent: (isIndented ifTrue: [ 1 ] ifFalse: [ 0 ]) around: [
		self
			formatCommentsBefore: aNode;
			visitNodeInParentheses: aNode ].
	"The selector that follows a receiver has one more level, and so has the comment before it."
	self indent: ((self endsReceiver: aNode) ifTrue: [ 1 ] ifFalse: [ 0 ]) around: [ self formatCommentsAfter: aNode ]
]

{ #category : 'visiting' }
EFFormatter >> visitNodeInParentheses: aNode [
	"Visit aNode and write its parentheses when it needs them."

	| needsParenthesis |
	needsParenthesis := self needsParenthesisFor: aNode.
	self
		bracketWith: (needsParenthesis
				 ifTrue: [ '()' ]
				 ifFalse: [ '' ])
		around: [
			needsParenthesis ifTrue: [ codeStream nextPutAll: self spacesInsideParenthesesString ].
			aNode acceptVisitor: self.
			(self placesItsComments: aNode) ifFalse: [ self formatComments: (self commentsAfterSelectorInside: aNode) ].
			needsParenthesis ifTrue: [ codeStream nextPutAll: self spacesInsideParenthesesString ] ]
		indentExtraSpaces: (needsParenthesis
				 ifTrue: [ 1 + self numberOfSpacesInsideParentheses ]
				 ifFalse: [ 0 ])
]

{ #category : 'visiting' }
EFFormatter >> visitParseErrorNode: aNode [
	self writeString: aNode value
]

{ #category : 'visiting - patterns' }
EFFormatter >> visitPatternBlockNode: aPatternBlockNode [ 
	codeStream nextPut: $`.
	self 
		bracketWith: '{}' 
		around: [self formatBlock: aPatternBlockNode]
]

{ #category : 'visiting - patterns' }
EFFormatter >> visitPatternWrapperBlockNode: aPatternWrapperBlockNode [
	self visitNode: aPatternWrapperBlockNode wrappedNode.
	codeStream nextPut: $`.
	self 
		bracketWith: '{}' 
		around: [self formatBlock: aPatternWrapperBlockNode]
]

{ #category : 'visiting' }
EFFormatter >> visitPragmaNode: aPragmaNode [

	| hackNoBrackets |
	"If the parent is an error, the '<' and '>' are already taken care of."
	hackNoBrackets := aPragmaNode parent isNotNil and: [ aPragmaNode parent isEnglobingError ].

	hackNoBrackets ifFalse: [ codeStream nextPut: $< ].
	self
		formatSelectorAndArguments: aPragmaNode
		firstSeparator: [
			aPragmaNode selector isInfix
				ifTrue: [ self space ] ]
		restSeparator: [ self space ].
	self addSpaceIfNeededForLastArgument: aPragmaNode.
	hackNoBrackets ifFalse: [ codeStream nextPut: $> ]
]

{ #category : 'visiting' }
EFFormatter >> visitReturnNode: aReturnNode [
	codeStream
		nextPut: $^;
		nextPutAll: self spacesAfterCaretSymbolInReturnString.
	self
		indentExtraSpaces: 1 + self numberOfSpacesAfterCaretSymbolInReturn
		around: [ self visitNode: aReturnNode value ]
]

{ #category : 'visiting' }
EFFormatter >> visitSequenceNode: aSequenceNode [
	self formatTemporariesFor: aSequenceNode.
	aSequenceNode comments
		ifNotEmpty: [ self formatCommentsFor: aSequenceNode;
						newLine ].
	self formatSequenceNodeStatementsFor: aSequenceNode
]

{ #category : 'visiting' }
EFFormatter >> visitVariableNode: aVariableNode [ 
	codeStream nextPutAll: aVariableNode name
]

{ #category : 'private' }
EFFormatter >> willBeMultiline: aNode [
  ^(self formattedSourceFor: aNode) includesAny: CharacterSet crlf
]

{ #category : 'utilities' }
EFFormatter >> with: firstCollection and: secondCollection do: aBlock separatedBy: separatorBlock [
	firstCollection isEmpty
		ifTrue: [ ^ self ].
	aBlock value: firstCollection first value: secondCollection first.
	2 to: firstCollection size do: [ :i | 
		separatorBlock value.
		aBlock value: (firstCollection at: i) value: (secondCollection at: i) ]
]

{ #category : 'private' }
EFFormatter >> writeString: aString [
	"Write the argument in the code stream and in addition maintent the line start position so that we can later compute the current line length."
	| index |
	index := aString lastIndexOfAnyOf: CharacterSet crlf startingAt: aString size ifAbsent: [ 0 ].
	codeStream nextPutAll: aString.
	index > 0
		ifTrue: [ lineStart := codeStream position - (aString size - index) ]
]
