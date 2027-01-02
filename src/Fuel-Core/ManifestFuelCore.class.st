"
I am Fuel, a fast serializer: I write a graph of objects in a binary format, and create it again later or in another image.

I serialize plain objects, and also classes, traits, methods, closures and contexts. A class can be written as a name, to find in the target image, or in full, with its methods.
The format is made for Pharo and not for exchanges with other languages or dialects. I need no special support from the virtual machine. For a format that people can read, see `STON-Core`.

## Entry points

`FLSerializer` and `FLMaterializer` hold the options, and have class messages for the simple cases.

```smalltalk
FLMaterializer materializeFromByteArray: (FLSerializer serializeToByteArray: #(1 $a 'text'))
```

The test class `FLUserGuidesTest`, in `Fuel-Core-Tests`, shows more uses.

## Interactions with other packages

*Depends on*:
- `Kernel-CodeModel` and `Traits`, to serialize the code.
- `Graphics-Primitives` and `Graphics-Display Objects`, to write points and rectangles in a compact way, and to copy words quickly in the streams.
- `Clap-Core`, for the command that loads a Fuel file from the command line.

*Used by*: `NewTools-Debugger-Fuel`, `Ombu` for its entries, `System-Identification` and `Iceberg`.

## Extension points

- `fuelIgnoredInstanceVariableNames`, on the class side, names the variables not to serialize.
- `fuelAfterMaterialization` is sent to each object once it is created again.
- `fuelAccept:` chooses how an object is serialized, for example to replace it by another one.
- `FLSerializer>>#when:substituteBy:` does the same for one serialization, without a change in the class.
- `FLMaterializer>>#migrateClassNamed:toClass:` reads objects whose class was renamed.
"
Class {
	#name : 'ManifestFuelCore',
	#superclass : 'PackageManifest',
	#category : 'Fuel-Core-Manifest',
	#package : 'Fuel-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestFuelCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'FileSystem-Disk')
]

{ #category : 'code-critics' }
ManifestFuelCore class >> ruleCollectionMessagesToExternalObjectRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#FLDecoder #initializeMigrations #false)) #'2021-06-20T13:59:18.830224+02:00') )
]

{ #category : 'code-critics' }
ManifestFuelCore class >> ruleCollectionProtocolRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#FLDecoder #initializeMigrations #false)) #'2021-06-20T13:59:15.531635+02:00') )
]

{ #category : 'meta data' }
ManifestFuelCore class >> ruleConsistencyCheckRuleV1FalsePositive [
^ #(#(#(#RGMethodDefinition #(#Float #serializeOn: #false)) #'2013-02-25T14:50:01.564000001+01:00') )
]

{ #category : 'meta data' }
ManifestFuelCore class >> ruleIfTrueBlocksRuleV1FalsePositive [
^ #(#(#(#RGMethodDefinition #(#FLLightGeneralMapper #visitSubstitution:by:onRecursionDo: #false)) #'2013-02-25T14:50:01.650000001+01:00') )
]

{ #category : 'code-critics' }
ManifestFuelCore class >> ruleJustSendsSuperRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#FLHeader #fuelAccept: #false)) #'2021-06-12T11:19:05.050307+00:00') )
]
