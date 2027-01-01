Extension { #name : 'LegacyClassDefinitionPrinter' }

{ #category : '*Traits' }
LegacyClassDefinitionPrinter >> traitDefinitionString [

	^ String streamContents: [ :s |
			  s
				  nextPutAll: 'Trait named: ';
				  nextPutAll: self forClass name printString;
				  newLine;
				  tab;
				  nextPutAll: ' uses: ';
				  nextPutAll: self forClass traitComposition traitCompositionExpression;
				  newLine;
				  tab;
				  nextPutAll: ' package: ';
				  print: self forClass category asString
			  "we do not want the # if category returns a symbol" ]
]

{ #category : '*Traits' }
LegacyClassDefinitionPrinter >> traitedMetaclassDefinitionString [

	^ self metaclassDefinitionString
]
