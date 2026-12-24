"
Abstract member for a font family
"
Class {
	#name : 'AbstractFontFamilyMember',
	#superclass : 'Object',
	#instVars : [
		'family',
		'styleName'
	],
	#category : 'Fonts-Infrastructure-Base',
	#package : 'Fonts-Infrastructure',
	#tag : 'Base'
}

{ #category : 'testing' }
AbstractFontFamilyMember class >> isAbstract [

	^ self name = #AbstractFontFamilyMember
]

{ #category : 'converting' }
AbstractFontFamilyMember >> asLogicalFontOfPointSize: pointSize [

	^LogicalFont
		familyName: self family familyName
		pointSize: pointSize
		stretchValue: self stretchValue
		weightValue: self weightValue
		slantValue: self slantValue
]

{ #category : 'accessing' }
AbstractFontFamilyMember >> family [

	^ family
]

{ #category : 'accessing' }
AbstractFontFamilyMember >> family: aFontFamily [

	family := aFontFamily
]

{ #category : 'comparing' }
AbstractFontFamilyMember >> isCloserMatchThan: otherMember toStretch: inputStretch weight: inputWeight slant: inputSlant [
	"Answer whether I match the wanted values better than otherMember. As in CSS font matching, the stretch matters first, then the slant, then the weight: a criterion only decides between members that are equal on the previous ones."

	| rank otherRank |
	rank := self matchRankForStretch: inputStretch weight: inputWeight slant: inputSlant.
	otherRank := otherMember matchRankForStretch: inputStretch weight: inputWeight slant: inputSlant.
	rank with: otherRank do: [ :mine :other | mine = other ifFalse: [ ^ mine < other ] ].
	^ false
]

{ #category : 'testing' }
AbstractFontFamilyMember >> isSimulatedSlant [
	"Answer whether my slant is computed from an upright font instead of coming from an italic or oblique font"

	^ false
]

{ #category : 'testing' }
AbstractFontFamilyMember >> isSimulatedStyle [
	"Return false by default, subclasses can override when they simulate the style"

	 ^false
]

{ #category : 'comparing' }
AbstractFontFamilyMember >> matchRankForStretch: inputStretch weight: inputWeight slant: inputSlant [
	"Answer my ranks for the wanted values, the most important criterion first. The smaller a rank, the better the match."

	^ {
		  (self stretchRankFor: inputStretch).
		  (self slantRankFor: inputSlant).
		  (self weightRankFor: inputWeight) }
]

{ #category : 'comparing' }
AbstractFontFamilyMember >> slantRankFor: inputSlant [
	"Italic and oblique are the same here: the font files named Oblique get the italic slant value. A simulated slant is only for families without a real one."

	self slantValue = LogicalFont slantRegular ifTrue: [
		^ inputSlant = LogicalFont slantRegular
			  ifTrue: [ 0 ]
			  ifFalse: [ 3 ] ].
	^ self isSimulatedSlant
		  ifTrue: [ 2 ]
		  ifFalse: [ 1 ]
]

{ #category : 'accessing' }
AbstractFontFamilyMember >> slantValue [
	self subclassResponsibility
]

{ #category : 'comparing' }
AbstractFontFamilyMember >> stretchRankFor: inputStretch [
	"For a regular or narrower stretch, prefer the narrower members, else the wider ones. The closest member comes first on each side."

	| difference isOnPreferredSide |
	difference := self stretchValue - inputStretch.
	isOnPreferredSide := inputStretch <= LogicalFont stretchRegular
		                     ifTrue: [ difference <= 0 ]
		                     ifFalse: [ difference >= 0 ].
	^ isOnPreferredSide
		  ifTrue: [ difference abs ]
		  ifFalse: [ LogicalFont stretchUltraExpanded + difference abs ]
]

{ #category : 'accessing' }
AbstractFontFamilyMember >> stretchValue [
	self subclassResponsibility
]

{ #category : 'accessing' }
AbstractFontFamilyMember >> styleName [
	"Answer the value of styleName"

	^ styleName
]

{ #category : 'accessing' }
AbstractFontFamilyMember >> styleName: anObject [
	"Set the value of styleName"

	styleName := anObject
]

{ #category : 'comparing' }
AbstractFontFamilyMember >> weightRankFor: inputWeight [
	"For a regular or medium weight, prefer the weights up to medium, then the lighter ones, then the heavier ones. For a lighter weight, prefer the lighter members, for a heavier weight the heavier ones. The closest member comes first on each side."

	| difference isOnPreferredSide penalty |
	difference := self weightValue - inputWeight.
	penalty := LogicalFont weightUltraBlack.
	(inputWeight between: LogicalFont weightRegular and: LogicalFont weightMedium) ifTrue: [
		difference < 0 ifTrue: [ ^ penalty - difference ].
		^ self weightValue <= LogicalFont weightMedium
			  ifTrue: [ difference ]
			  ifFalse: [ penalty * 2 + difference ] ].
	isOnPreferredSide := inputWeight < LogicalFont weightRegular
		                     ifTrue: [ difference <= 0 ]
		                     ifFalse: [ difference >= 0 ].
	^ isOnPreferredSide
		  ifTrue: [ difference abs ]
		  ifFalse: [ penalty + difference abs ]
]

{ #category : 'accessing' }
AbstractFontFamilyMember >> weightValue [
	self subclassResponsibility
]
