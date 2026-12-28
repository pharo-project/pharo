"
SUnit tests for QuotedPrintableMimeConverter
"
Class {
	#name : 'QuotedPrintableMimeConverterTest',
	#superclass : 'TestCase',
	#instVars : [
		'coder'
	],
	#category : 'Network-Tests-MIME',
	#package : 'Network-Tests',
	#tag : 'MIME'
}

{ #category : 'accessing' }
QuotedPrintableMimeConverterTest >> decode: string [
	^ coder mimeDecode: string as: String
]

{ #category : 'accessing' }
QuotedPrintableMimeConverterTest >> encode: string [
	^ coder mimeEncode: string
]

{ #category : 'running' }
QuotedPrintableMimeConverterTest >> setUp [
	super setUp.
	coder := QuotedPrintableMimeConverter
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeCRLF [

	self
		assert: (self decode: 'This is the first line=0D=0A and this is the second')
		equals: 'This is the first line
 and this is the second'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeCustomNewline [
	| decoder output |
	decoder := coder new.
	output := String new writeStream.
	decoder
		newline: String lf;
		mimeStream: 'foo=0D=0Abar' readStream;
		dataStream: output;
		mimeDecode.
	self
		assert: output contents
		equals: 'foo', String lf, 'bar'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeDecodedStrings [

	self
		assert: (self decode: 'Hätten Hüte ein ß im Namen, wären sie möglicherweise keine Hüte mehr')
		equals: 'Hätten Hüte ein ß im Namen, wären sie möglicherweise keine Hüte mehr'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeEncodedLineEnds [

	#( 'one=0Dtwo' 'one=0Atwo' 'one=0D=0Atwo' 'one=0D<r>two' 'one=0D<l>two' 'one=0D<r><l>two' ) do: [ :string |
		self assert: (self decode: string expandMacros) equals: 'one<r>two' expandMacros ]
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeIncompleteCode [

	#( 'a=0' 'a=' 'a=0 b' 'a= b' 'a=zz' ) do: [ :string |
		self assert: (self decode: string) equals: string ]
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeLineEnds [

	| lines |
	lines := #( '' 'one' '' '' 'two' '' ).
	{
		String cr.
		String lf.
		String crlf } do: [ :lineEnd | self assert: (self decode: (lineEnd join: lines)) equals: (String cr join: lines) ]
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeMixedLineEnds [

	self
		assert: (self decode: 'one<r><l>two<l>three<r><r>four<l><r><l>five<r><r><l>six' expandMacros)
		equals: 'one<r>two<r>three<r><r>four<r><r>five<r><r>six' expandMacros
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeSimpleStrings [

	self
		assert: (self decode: 'Z=FCrich')
		equals: 'Zürich'.
	self
		assert: (self decode: 'H=E4tten H=FCte ein =DF im Namen, w=E4ren sie m=F6glicherweise keine H=FCte mehr')
		equals: 'Hätten Hüte ein ß im Namen, wären sie möglicherweise keine Hüte mehr'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeSoftLinebreak [

	self
		assert: (self decode: 'This is text may not be=
 decoded as two lines')
		equals: 'This is text may not be decoded as two lines'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeSoftLinebreakCR [

	self
		assert: (self decode: 'This is text may not be=', String cr, ' decoded as two lines')
		equals: 'This is text may not be decoded as two lines'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeSoftLinebreakCRLF [

	self
		assert: (self decode: 'This is text may not be=', String crlf, ' decoded as two lines')
		equals: 'This is text may not be decoded as two lines'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testDecodeSoftLinebreakLF [

	self
		assert: (self decode: 'This is text may not be=', String lf, ' decoded as two lines')
		equals: 'This is text may not be decoded as two lines'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testEncodeCR [

	self
		assert: (self encode: 'This is the first line', String cr, 'and this is the second')
		equals: 'This is the first line=0D=0Aand this is the second'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testEncodeCRLF [

	self
		assert: (self encode: 'This is the first line', String crlf, 'and this is the second')
		equals: 'This is the first line=0D=0Aand this is the second'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testEncodeEncodedStrings [

	"An = becomes =3D and is then not decodable any more (only if you know you have to do it twice ;-) )"
	self
		assert: (self encode: 'Z=FCrich')
		equals: 'Z=3DFCrich'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testEncodeLF [

	self
		assert: (self encode: 'This is the first line', String lf, 'and this is the second')
		equals: 'This is the first line=0D=0Aand this is the second'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testEncodeLongLine [
	| input output |

	input := (String new: 74 withAll: $A), (String new: 47 withAll: $B).

	output := (String new: 74 withAll: $A), '=
', (String new: 47 withAll: $B).

	self
		assert: (self encode: input)
		equals: output
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testEncodeSimpleStrings [

	self
		assert: (self encode: 'Zürich')
		equals: 'Z=FCrich'.
	self
		assert: (self encode: 'Über die Fährverbindungen nach Föhr wüßte ich nicht viel')
		equals: '=DCber die F=E4hrverbindungen nach F=F6hr w=FC=DFte ich nicht viel'
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testEncodeSoftLinebreak [

	| original encoded |

	original :=
		'Cowards die many times before their deaths; The valiant never taste of death but once.
Of all the wonders that I yet have heard, it seems to me most strange that men should fear;
Seeing that death, a necessary end, will come when it will come'.

	encoded :=
		'Cowards die many times before their deaths; The valiant never taste of dea=
th but once.=0D=0AOf all the wonders that I yet have heard, it seems to me=
 most strange that men should fear;=0D=0ASeeing that death, a necessary en=
d, will come when it will come'.

	"When encoding soft line breaks the encoded breaks must be taken into
	account when calculating the maximum line length."
	self assert: (original lines anySatisfy: [ :line | line size > 76 ]).
	self deny: (encoded lines anySatisfy: [ :line | line size > 76 ]).

	self assert: (self encode: original) equals: encoded.
	self assert: (self decode: encoded) equals: original
]

{ #category : 'tests' }
QuotedPrintableMimeConverterTest >> testLongLine [
	| input output |

	input := (String new: 74 withAll: $A), (String new: 47 withAll: $B).

	output := (String new: 74 withAll: $A), '=
', (String new: 47 withAll: $B).

	self
		assert: (self encode: input)
		equals: output
]
