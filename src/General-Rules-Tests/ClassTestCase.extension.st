Extension { #name : 'ClassTestCase' }

{ #category : '*General-Rules-Tests' }
ClassTestCase >> testTraitExplicitRequirementMethodsMustBeImplementedInTheClassOrInASuperclass [

	self assertValidLintRule: ReExplicitRequirementMethodsRule new
]
