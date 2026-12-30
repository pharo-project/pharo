"
Regression tests for RubShoutStylerDecorator recomposition bounds, decorator unplugging (next: nil), and non-duplicate announcement registration, as well as RubExtraSelectionDecorator secondary selection range clamping.
"
Class {
	#name : 'RubStylerAndExtraSelectionDecoratorTest',
	#superclass : 'TestCase',
	#category : 'Rubric-Tests-Editing-Core',
	#package : 'Rubric-Tests',
	#tag : 'Editing-Core'
}

{ #category : 'tests' }
RubStylerAndExtraSelectionDecoratorTest >> testExtraSelectionDecoratorClampsSecondaryRangesToTextSize [

	| area decoratorClass customDecorator shapes |
	area := RubEditingArea new.
	area updateTextWith: 'alpha beta alph'.
	area extent: 400 @ 100.
	area selectFrom: 1 to: 5.
	decoratorClass := RubExtraSelectionDecorator newAnonymousSubclass.
	decoratorClass compile: 'visibleStringFrom: topLeft to: bottomRight ^ ''alpha beta alpha'''.
	customDecorator := decoratorClass new.
	area withoutDecoratorNamed: #findReplaceSelection.
	area withDecorator: customDecorator.
	shapes := customDecorator
		          computeSecondarySelectionShapesFrom: 0 @ 0
		          to: 400 @ 100.
	self assert: shapes size equals: 1.
	self assert: shapes first firstIndex equals: 12.
	self assert: shapes first lastIndex equals: area text size + 1
]

{ #category : 'tests' }
RubStylerAndExtraSelectionDecoratorTest >> testShoutStylerMidTextEditUnplugAndNoDuplicateSubscriptions [

	| area decorator styled lastLine |
	area := RubEditingArea new.
	area model: nil.
	area beForSmalltalkCode.
	area withDecoratorNamed: #shoutStyler.
	area updateTextWith: 'sampleMethod ^ 10 + 20'.
	decorator := area decoratorNamed: #shoutStyler.
	self assert: decorator isNotNil.
	decorator replaceFrom: 16 to: 17 with: '1234' asText.
	styled := area text copy.
	decorator stylerStyled: styled.
	lastLine := area paragraph lines last.
	self assert: lastLine last <= (area text size + 1).
	decorator next: decorator next.
	self
		assert: (area announcer subscriptions subscriptions count: [ :sub |
				 sub subscriber == decorator ])
		equals: 1.
	self shouldnt: [ area withoutShoutStyler ] raise: MessageNotUnderstood.
	self assert: (area decoratorNamed: #shoutStyler) isNil.
	self
		assert: (area announcer subscriptions subscriptions count: [ :sub |
				 sub subscriber == decorator ])
		equals: 0
]
