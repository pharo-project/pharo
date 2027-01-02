"
STONReader materializes objects using the Smalltalk Object Notation format.

This parser is backwards compatible with standard JSON.

Customization options are:

- acceptUnknownClasses <Boolean> default is false
	if true, unknown class names are allowed, the standard #mapClass (Dictionary) is instanciated and the class name is added under #classNameKey (#className)
	if false, unknown class names result in a NotFound error
- convertNewLines <Boolean> default is false
	if true, any unescaped EOL sequence CR, LF or CRLF inside strings or symbols is read and converted as the chosen EOL sequence
	if false, CR, LF and CRLF are read unmodified
- newLine <String> default is String cr
	sequence to use as EOL
- allowObjects <Boolean> default is true
	if false, only generic lists (Array), maps (Dictionary with string/symbol keys) and primitive literals are accepted; arbitrary class instantiation, references, fractions and associations are rejected
- jsonMode <Boolean> default is false
	if true, implies allowObjects = false and only strict JSON values (objects with double-quoted string keys, arrays, double-quoted strings, numbers, booleans and null) are accepted
"
Class {
	#name : 'STONReader',
	#superclass : 'Object',
	#instVars : [
		'readStream',
		'objects',
		'classes',
		'unresolvedReferences',
		'stringStream',
		'acceptUnknownClasses',
		'newLine',
		'convertNewLines',
		'allowObjects',
		'jsonMode'
	],
	#category : 'STON-Core-Reader',
	#package : 'STON-Core',
	#tag : 'Reader'
}

{ #category : 'instance creation' }
STONReader class >> on: readStream [
	^ self new
		on: readStream;
		yourself
]

{ #category : 'initialization' }
STONReader >> acceptUnknownClasses: boolean [
	acceptUnknownClasses := boolean
]

{ #category : 'initialization' }
STONReader >> allowComplexMapKeys: boolean [
	"This is a no-op, this used to be an option, but it is now always enabled"
]

{ #category : 'initialization' }
STONReader >> allowObjects: boolean [
	allowObjects := boolean
]

{ #category : 'testing' }
STONReader >> atEnd [
	^ readStream atEnd
]

{ #category : 'initialization' }
STONReader >> close [
	readStream ifNotNil: [
		readStream close.
		readStream := nil ]
]

{ #category : 'private' }
STONReader >> consumeWhitespace [
	"Strip whitespaces from the input stream."

	[ readStream atEnd not and: [ readStream peek isSeparator ] ]
		whileTrue: [ readStream next ]
]

{ #category : 'initialization' }
STONReader >> convertNewLines: boolean [
	"When true, any newline CR, LF or CRLF read unescaped inside strings or symbols
	will be converted to the newline convention chosen, see #newLine:
	The default is false, not doing any conversions."

	convertNewLines := boolean
]

{ #category : 'error handling' }
STONReader >> error: aString [
	| streamPosition |
	"Remain compatible with streams that don't understand #position"
	streamPosition := [ readStream position ]
		on: MessageNotUnderstood do: [ nil ].
	^ STONReaderError signal: aString streamPosition: streamPosition
]

{ #category : 'private' }
STONReader >> expectChar: character [
	"Expect character and consume input and optional whitespace at the end,
	 throw an error otherwise."

	(self matchChar: character)
		ifFalse: [ self error: character asString, ' expected' ]
]

{ #category : 'initialization' }
STONReader >> initialize [
	super initialize.
	objects := IdentityDictionary new.
	classes := IdentityDictionary new.
	acceptUnknownClasses := convertNewLines := jsonMode := false.
	allowObjects := true.
	newLine := String cr.
	unresolvedReferences := 0
]

{ #category : 'private' }
STONReader >> isClassChar: char [
	^ char isAlphaNumeric or: [ char = $_ ]
]

{ #category : 'private' }
STONReader >> isClassStartChar: char [
	^ char isLetter and: [ char isUppercase ]
]

{ #category : 'private' }
STONReader >> isSimpleSymbolChar: char [
	^char isLetter or: ['0123456789-_./' includes: char]
]

{ #category : 'initialization' }
STONReader >> jsonMode: boolean [
	jsonMode := boolean.
	boolean ifTrue: [ allowObjects := false ]
]

{ #category : 'private' }
STONReader >> lookupClass: name [
	"name is a symbol at this point"
	Smalltalk globals
		at: name
		ifPresent: [ :class | ^ class ].
	"note that classes is an identity dictionary"
	^ classes
		at: name
		ifAbsentPut: [
			Object allSubclasses
				detect: [ :class | class isMeta not and: [ class stonName = name ]  ]
				ifNone: [ NotFound signalFor: name ] ]
]

{ #category : 'private' }
STONReader >> match: string do: block [
	"Try to read and consume string and execute block if successful.
	Else do nothing (but do not back up)"

	(string allSatisfy: [ :each | readStream peekFor: each ])
		ifTrue: [
			self consumeWhitespace.
			block value ]
]

{ #category : 'private' }
STONReader >> matchChar: character [
	"Tries to match character, consume input and
	answer true if successful and consumes whitespace at the end."

	^ (readStream peekFor: character)
		ifTrue: [
			self consumeWhitespace.
			true ]
		ifFalse: [ false ]
]

{ #category : 'accessing' }
STONReader >> maxNumberExponent [
	^ 1000
]

{ #category : 'initialization' }
STONReader >> newLine: string [
	"Set the newline convention to be used when converting newlines, see #convertNewLines"

	newLine := string
]

{ #category : 'private' }
STONReader >> newReference [
	| index reference |
	index := objects size + 1.
	reference := STONReference index: index.
	objects at: index put: reference.
	^ reference
]

{ #category : 'public' }
STONReader >> next [
	| object |
	self consumeWhitespace.
	object := self parseValue.
	unresolvedReferences > 0
		ifTrue: [ self processSubObjectsOf: object ].
	unresolvedReferences = 0
		ifFalse: [ self error: 'Inconsistent reference resolution' ].
	^ object
]

{ #category : 'initialization' }
STONReader >> on: aReadStream [
	readStream := aReadStream
]

{ #category : 'parsing-internal' }
STONReader >> parseCharacter [
	| char |
	^ (char := readStream next) = $\
		ifTrue: [ self parseEscapedCharacter ]
		ifFalse: [ char ]
]

{ #category : 'parsing-internal' }
STONReader >> parseCharacterConvertingNewLinesOn: writeStream [
	| char |
	(char := readStream next) = $\
		ifTrue: [ writeStream nextPut: self parseEscapedCharacter ]
		ifFalse: [
			char = Character lf
				ifTrue: [ writeStream nextPutAll: newLine ]
				ifFalse: [
					char = Character cr
						ifTrue: [
							readStream peekFor: Character lf.
							writeStream nextPutAll: newLine ]
						ifFalse: [ writeStream nextPut: char ] ] ]
]

{ #category : 'private' }
STONReader >> parseCharacterHex [
	| value codePoint |
	value := self parseCharacterHex4Value.
	(value < 16rD800 or: [ value > 16rDBFF ])
		ifTrue: [ codePoint := value ]
		ifFalse: [ | leadSurrogate trailSurrogate |
			"Characters not in the Basic Multilingual Plane are encoded as a UTF-16 surrogate pair"
			"See https://tools.ietf.org/html/rfc7159#section-7"
			leadSurrogate := value.
			trailSurrogate := self parseTrailingSurrogateHexEscape.
			codePoint := (leadSurrogate - 16rD800) * 16r400 + (trailSurrogate - 16rDC00).
			codePoint := 16r10000 + codePoint ].
	^ Character codePoint: codePoint
]

{ #category : 'private' }
STONReader >> parseCharacterHex4Value [
	| value |
	value := self parseCharacterHexDigit.
	3 timesRepeat: [
		value := (value << 4) + self parseCharacterHexDigit ].
	^ value
]

{ #category : 'parsing-internal' }
STONReader >> parseCharacterHexDigit [
	| digit |
	readStream atEnd ifFalse: [
		digit := readStream next asInteger.
		(digit between: "$0" 48 and: "$9" 57)
			ifTrue: [ ^ digit - 48 ].
		(digit between: "$A" 65 and: "$F" 70)
			ifTrue: [ ^ digit - 55 ].
		(digit between: "$a" 97 and: "$f" 102)
			ifTrue: [ ^ digit - 87 ] ].
	self error: 'hex-digit expected'
]

{ #category : 'parsing-internal' }
STONReader >> parseClass [
	| className |
	className := self stringStreamContents: [ :stream |
		[ readStream atEnd not and: [ self isClassChar: readStream peek ] ] whileTrue: [
			stream nextPut: readStream next ] ].
	self consumeWhitespace.
	^ self lookupClass: className asSymbol
]

{ #category : 'parsing-internal' }
STONReader >> parseConstantDo: block [
	"Parse and consume either true|false|nil|null and execute block
	or else do nothing (but do not back up).
	Hand written implementation to avoid the use of #position:"

	(readStream peek = $t)
		ifTrue: [
			^ self match: 'true' do: [ block value: true ] ].
	(readStream peek = $f)
		ifTrue: [
			^ self match: 'false' do: [ block value: false ] ].
	(readStream peek = $n)
		ifTrue: [
			readStream next.
			(jsonMode not and: [ readStream peek = $i ])
				ifTrue: [
					self match: 'il' do: [ block value: nil ] ].
			(readStream peek = $u)
				ifTrue: [
					self match: 'ull' do: [ block value: nil ] ] ]
]

{ #category : 'parsing-internal' }
STONReader >> parseEscapedCharacter [
	| char |
	char := readStream next.
	(jsonMode not and: [ char = $' ])
		ifTrue: [ ^ char ].
	(#($" $/ $\) includes: char)
		ifTrue: [ ^ char ].
	char = $b
		ifTrue: [ ^ Character backspace ].
	char = $f
		ifTrue: [ ^ Character newPage ].
	char = $n
		ifTrue: [ ^ Character lf ].
	char = $r
		ifTrue: [ ^ Character cr ].
	char = $t
		ifTrue: [ ^ Character tab ].
	char = $u
		ifTrue: [ ^ self parseCharacterHex ].
	self error: 'invalid escape character \' , (String with: char).
	^ char
]

{ #category : 'parsing' }
STONReader >> parseList [
	| reference array |
	reference := self newReference.
	array := STON listClass streamContents: [ :stream |
		self parseListDo: [ :each | stream nextPut: each ] ].
	self setReference: reference to: array.
	^ array
]

{ #category : 'parsing' }
STONReader >> parseListDo: block [
	| index |
	self expectChar: $[.
	(self matchChar: $]) ifTrue: [ ^ self ]. "short cut for empty lists"
	index := 1.
	[ readStream atEnd ] whileFalse: [
		block cull: self parseValue cull: index.
		(self matchChar: $]) ifTrue: [ ^ self ].
		index := index + 1.
		self expectChar: $, ].
	self error: 'end of list expected'
]

{ #category : 'parsing' }
STONReader >> parseListSingleton [
	| value |
	value := nil.
	self parseListDo: [ :each :index |
		index = 1 ifTrue: [ value := each ] ].
	^ value
]

{ #category : 'parsing' }
STONReader >> parseMap [
	| map |
	map := STON mapClass new.
	self storeReference: map.
	self parseMapDo: [ :key :value |
		map at: key put: value ].
	^ map
]

{ #category : 'parsing' }
STONReader >> parseMapDo: block [
	self expectChar: ${.
	(self matchChar: $}) ifTrue: [ ^ self ]. "short cut for empty maps"
	[ readStream atEnd ] whileFalse: [ | name value |
		name := jsonMode
			ifTrue: [ self parseString ]
			ifFalse: [
				| parsedKey |
				parsedKey := self parseSimpleValue.
				(allowObjects or: [ parsedKey isString ])
					ifFalse: [ self error: 'map keys must be strings' ].
				parsedKey ].
		self expectChar: $:.
		value := self parseValue.
		block value: name value: value.
		"The above is a more efficient way to say 'self parseValue' and using the returned association"
		(self matchChar: $}) ifTrue: [ ^ self ].
		self expectChar: $, ].
	self error: 'end of map expected'
]

{ #category : 'parsing' }
STONReader >> parseMapOrListRepresentation [
	"Parse either a map or list to be used as a representation, not considering it as a referenceable object"
	readStream atEnd
		ifFalse: [
			readStream peek = ${
				ifTrue: [ | map |
					map := STON mapClass new.
					self parseMapDo: [ :key :value |
						map at: key put: value ].
					^ map ].
			readStream peek = $[
				ifTrue: [
					^ STON listClass streamContents: [ :stream |
						self parseListDo: [ :each | stream nextPut: each ] ] ] ].
	self error: 'invalid input'
]

{ #category : 'parsing' }
STONReader >> parseNamedInstVarsFor: anObject [

	| class |
	class := anObject class.

	self parseMapDo: [ :instVarName :value |
			class
				slotNamed: instVarName
				ifFound: [ :slot | slot write: value to: anObject ]
				ifNone: [ InstanceVariableNotFound signalFor: instVarName asString ] ]
]

{ #category : 'parsing-internal' }
STONReader >> parseNumber [
	| negated number |
	negated := readStream peekFor: $-.
	number := self parseRequiredNumberInteger.
	(readStream peekFor: $/)
		ifTrue: [ | denominator |
			allowObjects ifFalse: [ self error: 'fractions are not allowed' ].
			denominator := self parseRequiredNumberInteger.
			denominator = 0 ifTrue: [ self error: 'Zero denominator' ].
			number := Fraction numerator: number denominator: denominator.
			(readStream peekFor: $s)
				ifTrue: [ number := ScaledDecimal newFromNumber: number scale: self parseRequiredNumberInteger ] ]
		ifFalse: [ | isFloat |
			isFloat := false.
			(readStream peekFor: $.)
				ifTrue: [
					(readStream atEnd or: [ readStream peek isDigit not ])
						ifTrue: [ self error: 'fraction digits expected' ].
					number := number + self parseNumberFraction.
					isFloat := true ].
			((readStream peekFor: $e) or: [ readStream peekFor: $E ])
				ifTrue: [ | exponent |
					exponent := self parseNumberExponentValue.
					exponent < 0 ifTrue: [ isFloat := true ].
					number := number * (10 raisedTo: exponent) ].
			isFloat
				ifTrue: [ number := number asFloat ] ].
	negated
		ifTrue: [ number := number negated ].
	self consumeWhitespace.
	^ number
]

{ #category : 'parsing-internal' }
STONReader >> parseNumberExponent [
	^ 10 raisedTo: self parseNumberExponentValue
]

{ #category : 'parsing-internal' }
STONReader >> parseNumberExponentValue [
	| number negated maxExponent |
	number := 0.
	maxExponent := self maxNumberExponent.
	(negated := readStream peekFor: $-)
		ifFalse: [ readStream peekFor: $+ ].
	(readStream atEnd or: [ readStream peek isDigit not ])
		ifTrue: [ self error: 'exponent digits expected' ].
	[ readStream atEnd not and: [ readStream peek isDigit ] ]
		whileTrue: [
			number := 10 * number + readStream next digitValue.
			number > maxExponent
				ifTrue: [ self error: 'number exponent out of range' ] ].
	^ negated
		ifTrue: [ number negated ]
		ifFalse: [ number ]
]

{ #category : 'parsing-internal' }
STONReader >> parseNumberFraction [
	| number power |
	number := 0.
	power := 1.
	[ readStream atEnd not and: [ readStream peek isDigit ] ] whileTrue: [
		number := 10 * number + readStream next digitValue.
		power := power * 10 ].
	^ number / power
]

{ #category : 'parsing-internal' }
STONReader >> parseNumberInteger [
	| number |
	number := 0.
	[ readStream atEnd not and: [ readStream peek isDigit ] ] whileTrue: [
		number := 10 * number + readStream next digitValue ].
	^ number
]

{ #category : 'parsing' }
STONReader >> parseObject [
	| targetClass reference object |
	[
		reference := self newReference.
		targetClass := self parseClass.
		object := targetClass fromSton: self .
		self setReference: reference to: object ]
		on: NotFound
		do: [ :notFound |
			acceptUnknownClasses
				ifTrue: [
					object := STON mapClass new.
					self storeReference: object.
					self parseMapDo: [ :key :value |
						object at: key put: value ].
					object at: STON classNameKey put: notFound object ]
				ifFalse: [ self error: 'Cannot resolve class named ', notFound object printString ] ].
	^ object
]

{ #category : 'parsing-internal' }
STONReader >> parseReference [
	| index |
	self expectChar: $@.
	index := self parseRequiredNumberInteger.
	self consumeWhitespace.
	unresolvedReferences := unresolvedReferences + 1.
	^ STONReference index: index
]

{ #category : 'parsing-internal' }
STONReader >> parseRequiredNumberInteger [
	(readStream atEnd or: [ readStream peek isDigit not ])
		ifTrue: [ self error: 'integer digits expected' ].
	^ self parseNumberInteger
]

{ #category : 'parsing' }
STONReader >> parseSimpleValue [
	| char |
	readStream atEnd ifFalse: [
		char := readStream peek.
		(allowObjects and: [ self isClassStartChar: char ])
			ifTrue: [ ^ self parseObject ].
		char = ${
			ifTrue: [ ^ self parseMap ].
		char = $[
			ifTrue: [ ^ self parseList ].
		(char = $" or: [ jsonMode not and: [ char = $' ] ])
			ifTrue: [ ^ self parseString ].
		(jsonMode not and: [ char = $# ])
			ifTrue: [ ^ self parseSymbol ].
		(allowObjects and: [ char = $@ ])
			ifTrue: [ ^ self parseReference ].
		(char = $- or: [ char isDigit ])
			ifTrue: [ ^ self parseNumber ].
		self parseConstantDo: [ :value | ^ value ] ].
	self error: 'invalid input'
]

{ #category : 'parsing-internal' }
STONReader >> parseString [
	^ self parseStringInternal
]

{ #category : 'parsing-internal' }
STONReader >> parseStringInternal [
	| result delimiter |
	delimiter := readStream next.
	(delimiter = $" or: [ jsonMode not and: [ delimiter = $' ] ])
		ifFalse: [ self error: (jsonMode ifTrue: [ '" expected' ] ifFalse: [ ''' or " expected' ]) ].
	result := self
		stringStreamContents: [ :stream |
			convertNewLines
				ifTrue: [
					[ readStream atEnd or: [ readStream peek = delimiter ] ]
						whileFalse: [ self parseCharacterConvertingNewLinesOn: stream ] ]
				ifFalse: [
					[ readStream atEnd or: [ readStream peek = delimiter ] ]
						whileFalse: [ stream nextPut: self parseCharacter ] ] ].
	self expectChar: delimiter.
	^ result
]

{ #category : 'parsing-internal' }
STONReader >> parseSymbol [
	| string |
	self expectChar: $#.
	readStream peek = $'
		ifTrue: [ ^ self parseStringInternal asSymbol ].
	string := self stringStreamContents: [ :stream |
		[ readStream atEnd not and: [ self isSimpleSymbolChar: readStream peek ] ] whileTrue: [
			stream nextPut: readStream next ] ].
	string isEmpty
		ifFalse: [
			self consumeWhitespace.
			^ string asSymbol ].
	self error: 'unexpected input'
]

{ #category : 'private' }
STONReader >> parseTrailingSurrogateHexEscape [
	(readStream next = $\ and: [ readStream next = $u ])
		ifTrue: [ ^ self parseCharacterHex4Value ]
		ifFalse: [ self error: 'trailing surrogate hex escape expected' ]
]

{ #category : 'parsing' }
STONReader >> parseValue [
	| value |
	value := self parseSimpleValue.
	^ (allowObjects and: [ self matchChar: $: ])
		ifTrue: [ STON associationClass key: value value: self parseValue ]
		ifFalse: [ value ]
]

{ #category : 'private' }
STONReader >> processSubObjectsOf: object [
	| unresolvedReferencesCount |
	unresolvedReferencesCount := unresolvedReferences.
	object stonProcessSubObjects: [ :each |
		each isStonReference
			ifTrue: [ self resolveReference: each ]
			ifFalse: [
				each stonContainSubObjects
					ifTrue: [ self processSubObjectsOf: each ]
					ifFalse: [ each ] ] ].
	unresolvedReferencesCount > unresolvedReferences
		ifTrue: [ object stonPostReferenceResolution ].
	^ object
]

{ #category : 'initialization' }
STONReader >> reset [
	unresolvedReferences := 0.
	objects removeAll
]

{ #category : 'private' }
STONReader >> resolveReference: reference [
	unresolvedReferences := unresolvedReferences - 1.
	^ self resolveReferenceIndex: reference index
]

{ #category : 'private' }
STONReader >> resolveReferenceIndex: index [
	^ objects
		at: index
		ifAbsent: [ self error: 'Cannot resolve reference @' , index printString ]
]

{ #category : 'private' }
STONReader >> setReference: reference to: object [
	objects at: reference index put: object
]

{ #category : 'private' }
STONReader >> storeReference: object [
	| index |
	index := objects size + 1.
	objects at: index put: object.
	^ index
]

{ #category : 'private' }
STONReader >> stringStreamContents: block [
	stringStream ifNil: [
		stringStream := (String new: 32) writeStream ].
	
	stringStream originalContents isWideString 
		ifTrue: [ stringStream := (String new: 32) writeStream ]  
		ifFalse: [ stringStream reset ].
	
	block value: stringStream.
	^ stringStream contents
]
