"
I hold `MockObject`, an object that a test teaches which messages to expect and what to answer. `TestCase>>#verify:` then checks that it received them, in this order.

```smalltalk
| mock |
mock := MockObject new.
mock on: #name respond: 'Pharo'.
mock name
```

`MockUnorderedObject` ignores the order of the messages.

*Used by*: `Refactoring-UI-Tests`, `SystemCommands-PackageCommands-Tests` and `Rubric-SpecFindReplaceDialog-Tests`.
"
Class {
	#name : 'ManifestSUnitMockObjects',
	#superclass : 'PackageManifest',
	#category : 'SUnit-MockObjects-Manifest',
	#package : 'SUnit-MockObjects',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestSUnitMockObjects class >> ruleLiteralArrayContainsSuspiciousTrueFalseOrNilRuleV1FalsePositive [
	^ #(#(#(#RGMetaclassDefinition #(#ManifestSUnitMockObjects)) #'2023-01-19T00:09:26.194869+01:00') )
]

{ #category : 'code-critics' }
ManifestSUnitMockObjects class >> ruleSentNotImplementedRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'Teachable class' #example #true)) #'2023-01-19T00:08:17.533291+01:00') )
]
