Extension { #name : 'String' }

{ #category : '*Deprecated15' }
String >> translateFrom: start  to: stop  table: table [
	"translate the characters in the string by the given table, in place"

	self deprecated: 'Use #collect: instead, or #asLowercase and #asUppercase to change the case.' in: #Pharo15.
	self class translate: self from: start to: stop table: table
]

{ #category : '*Deprecated15' }
String >> translateToLowercase [
	"Translate all characters to lowercase, in place"

	self deprecated: 'Use #asLowercase instead. Note that #asLowercase answers a copy and does not change the receiver.' in: #Pharo15.
	self class translate: self from: 1 to: self size table: LowercasingTable
]

{ #category : '*Deprecated15' }
String >> translateToUppercase [
	"Translate all characters to uppercase, in place"

	self deprecated: 'Use #asUppercase instead. Note that #asUppercase answers a copy and does not change the receiver.' in: #Pharo15.
	self class translate: self from: 1 to: self size table: UppercasingTable
]

{ #category : '*Deprecated15' }
String >> translateWith: table [
	"translate the characters in the string by the given table, in place"

	self deprecated: 'Use #collect: instead, or #asLowercase and #asUppercase to change the case.' in: #Pharo15.
	self class translate: self from: 1 to: self size table: table
]
