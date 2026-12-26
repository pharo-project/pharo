Class {
	#name : 'FreeTypeFontFamilyTest',
	#superclass : 'TestCase',
	#category : 'FreeType-Tests-FontManager',
	#package : 'FreeType-Tests',
	#tag : 'FontManager'
}

{ #category : 'helpers' }
FreeTypeFontFamilyTest >> familyWithStyles: styleNames [
	"Answer a family whose only members are the ones named styleNames, without any simulated member"

	| family |
	family := FreeTypeFontFamily new
		          familyName: 'Test Sans';
		          yourself.
	family addMembersFromFileInfos: (styleNames collect: [ :each |
		 FreeTypeFileInfo new
			 familyName: 'Test Sans';
			 styleName: each;
			 italic: (each includesSubstring: 'Italic');
			 bold: false;
			 index: 0;
			 extractAttributesFromNames;
			 yourself ]).
	^ family
]

{ #category : 'helpers' }
FreeTypeFontFamilyTest >> styleChosenAmong: styleNames stretch: aStretch [

	^ ((self familyWithStyles: styleNames)
		   closestMemberWithStretchValue: aStretch
		   weightValue: LogicalFont weightRegular
		   slantValue: LogicalFont slantRegular) styleName
]

{ #category : 'helpers' }
FreeTypeFontFamilyTest >> styleChosenAmong: styleNames weight: aWeight slant: aSlant [

	^ ((self familyWithStyles: styleNames)
		   closestMemberWithStretchValue: LogicalFont stretchRegular
		   weightValue: aWeight
		   slantValue: aSlant) styleName
]

{ #category : 'tests - slant' }
FreeTypeFontFamilyTest >> testBoldItalicRequestPrefersTheSlantToTheWeight [

	self
		assert: (self styleChosenAmong: #( 'Bold' 'Italic' ) weight: LogicalFont weightBold slant: LogicalFont slantItalic)
		equals: 'Italic'
]

{ #category : 'tests - simulated styles' }
FreeTypeFontFamilyTest >> testBoldItalicRequestSelectsSimulatedBoldOfRealItalic [

	| family member |
	family := self familyWithStyles: #( 'Regular' 'Italic' ).
	family addSimulatedMembers.
	member := family
		          closestMemberWithStretchValue: LogicalFont stretchRegular
		          weightValue: LogicalFont weightBold
		          slantValue: LogicalFont slantItalic.
	self assert: member isSimulatedStyle.
	self assert: member slantValue equals: LogicalFont slantItalic.
	self assert: member weightValue equals: LogicalFont weightBold
]

{ #category : 'tests - slant' }
FreeTypeFontFamilyTest >> testItalicRequestPrefersItalicOfAnotherWeight [

	self
		assert:
		(self styleChosenAmong: #( 'Regular' 'Semibold Italic' ) weight: LogicalFont weightRegular slant: LogicalFont slantItalic)
		equals: 'Semibold Italic'
]

{ #category : 'tests - simulated styles' }
FreeTypeFontFamilyTest >> testItalicRequestPrefersRealItalicToSimulatedOblique [

	| family member |
	family := self familyWithStyles: #( 'Regular' 'Semibold Italic' ).
	family addSimulatedMembers.
	member := family
		          closestMemberWithStretchValue: LogicalFont stretchRegular
		          weightValue: LogicalFont weightRegular
		          slantValue: LogicalFont slantItalic.
	self assert: member styleName equals: 'Semibold Italic'
]

{ #category : 'tests - simulated styles' }
FreeTypeFontFamilyTest >> testItalicRequestWithoutItalicSelectsSimulatedOblique [

	| family member |
	family := self familyWithStyles: #( 'Regular' ).
	family addSimulatedMembers.
	member := family
		          closestMemberWithStretchValue: LogicalFont stretchRegular
		          weightValue: LogicalFont weightRegular
		          slantValue: LogicalFont slantItalic.
	self assert: member isSimulatedStyle.
	self assert: member slantValue equals: LogicalFont slantItalic.
	self assert: member weightValue equals: LogicalFont weightRegular
]

{ #category : 'tests - weight' }
FreeTypeFontFamilyTest >> testLightRequestPrefersLighterWeight [

	self
		assert: (self styleChosenAmong: #( 'Thin' 'Regular' ) weight: LogicalFont weightLight slant: LogicalFont slantRegular)
		equals: 'Thin'
]

{ #category : 'tests - slant' }
FreeTypeFontFamilyTest >> testObliqueRequestPrefersItalicOfAnotherWeight [

	self
		assert: (self styleChosenAmong: #( 'Regular' 'Bold Italic' ) weight: LogicalFont weightRegular slant: LogicalFont slantOblique)
		equals: 'Bold Italic'
]

{ #category : 'tests - stretch' }
FreeTypeFontFamilyTest >> testRegularStretchRequestPrefersNarrowerMember [

	self assert: (self styleChosenAmong: #( 'Condensed' 'SemiExpanded' ) stretch: LogicalFont stretchRegular) equals: 'Condensed'
]

{ #category : 'tests - weight' }
FreeTypeFontFamilyTest >> testRegularWeightRequestPrefersLighterToSemibold [

	self
		assert: (self styleChosenAmong: #( 'Thin' 'Semibold' ) weight: LogicalFont weightRegular slant: LogicalFont slantRegular)
		equals: 'Thin'
]

{ #category : 'tests - weight' }
FreeTypeFontFamilyTest >> testRegularWeightRequestPrefersMediumToLight [

	self
		assert:
		(self styleChosenAmong: #( 'Light' 'Medium' 'Semibold' ) weight: LogicalFont weightRegular slant: LogicalFont slantRegular)
		equals: 'Medium'
]

{ #category : 'tests - weight' }
FreeTypeFontFamilyTest >> testSemiboldRequestPrefersHeavierWeight [

	self
		assert: (self styleChosenAmong: #( 'Medium' 'Black' ) weight: LogicalFont weightSemiBold slant: LogicalFont slantRegular)
		equals: 'Black'
]

{ #category : 'tests - stretch' }
FreeTypeFontFamilyTest >> testStretchIsPreferredToSlant [

	self
		assert: ((self familyWithStyles: #( 'Condensed Italic' 'Regular' ))
			 closestMemberWithStretchValue: LogicalFont stretchRegular
			 weightValue: LogicalFont weightRegular
			 slantValue: LogicalFont slantItalic) styleName
		equals: 'Regular'
]

{ #category : 'tests - slant' }
FreeTypeFontFamilyTest >> testUprightRequestPrefersUprightOfAnotherWeight [

	self
		assert: (self styleChosenAmong: #( 'Italic' 'Bold' ) weight: LogicalFont weightRegular slant: LogicalFont slantRegular)
		equals: 'Bold'
]

{ #category : 'tests - stretch' }
FreeTypeFontFamilyTest >> testWideStretchRequestPrefersWiderMember [

	self assert: (self styleChosenAmong: #( 'Regular' 'Expanded' ) stretch: LogicalFont stretchSemiExpanded) equals: 'Expanded'
]
