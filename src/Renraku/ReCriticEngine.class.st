"
I am the entry point of Renraku, the code critic framework: I compute the critiques of a code entity (a package, a class, a method...). For an entity, I take the rules that apply to it, drop the ones banned for it, run the others and collect what they report.

I answer two kinds of critiques:
- `critiquesOf:` runs the rules on the entity itself (method, class and package rules);
- `nodeCritiquesOf:` runs the AST node rules (subclasses of `ReNodeBasedRule`) on every node of a method.

`CompiledMethod>>#critiques` answers both; `ClassDescription>>#critiques` and `Package>>#critiques` answer the first.

## Examples

```
ReCriticEngine exampleCritiquesOfAMethod
```

## Design Rationale

- I am a singleton with a class-side facade (`ReCriticEngine critiquesOf: anEntity`), so that clients do not need to keep an engine. I hold no state: the rules come from the `ReRuleManager` of the package of the entity (`ReRuleManager class>>#managerFor:`), the bans from the manifest of the package (`TheManifestBuilder`).
- The entity chooses its rules (`suitableRulesFrom:`), so the same engine serves packages, classes and methods through double dispatch.
- A rule that fails does not stop the others: its error is handed to `ReExceptionStrategy current`, which may log it, ignore it, pass it, or answer an `ReExceptionProperty` that is collected with the critiques.
- Node rules have their own entry point because they are run on every node of a method: bans are checked once per method rather than once per node, and rewrite rules work on a copy of the AST so that they cannot change the method.
- I yield the processor after each rule, so that computing critiques in the background (e.g. while browsing) does not freeze the user interface.
- Each computation is announced on `ReSystemAnnouncer uniqueInstance` as an `ReEntityCriticized` event, so that tools can follow the critiques without asking me again.

## Usage

Who uses me:
1. Code entities ask me their critiques: `CompiledMethod>>#critiques`, `ClassDescription>>#critiques`, `Package>>#critiques`, `OCProgramNode>>#critiques`.
2. Tools use these methods or call me directly: the critic browsers (`StCritiqueBrowserPresenter`, `StSingleCritiqueResultListPresenter`), Calypso (`ClyAllCritiqueQuery`, `CBCritiquesCache`), Iceberg before a commit (`IceCritiquesVisitor`).
3. `ReAbstractCritique>>#guidedBan` calls `guidedBy:ban:`, which asks the user at which level (method, class, package, image...) to ban the rule of a critique, then bans it there.

My answers are fresh sets of critiques computed on each call; I do not cache them (`CBCritiquesCache` does it for Calypso).
"
Class {
	#name : 'ReCriticEngine',
	#superclass : 'Object',
	#classInstVars : [
		'uniqueInstance'
	],
	#category : 'Renraku-Utility',
	#package : 'Renraku',
	#tag : 'Utility'
}

{ #category : 'running' }
ReCriticEngine class >> critiquesOf: anEntity [

	^ self uniqueInstance critiquesOf: anEntity
]

{ #category : 'examples' }
ReCriticEngine class >> exampleCritiquesOfAMethod [
	"The critiques of a method: those of the method rules followed by those of the AST node rules, as CompiledMethod>>#critiques collects them. Point>>#isSelfEvaluating refers to its class by name, which a rule reports."

	<example>
	| engine method |
	engine := self instanceUnique.
	method := Point >> #isSelfEvaluating.
	^ ((engine critiquesOf: method) , (engine nodeCritiquesOf: method)) inspect
]

{ #category : 'instances' }
ReCriticEngine class >> instanceUnique [
	"The engine shared by the whole image."

	<sampleInstance>
	^ self uniqueInstance
]

{ #category : 'running' }
ReCriticEngine class >> nodeCritiquesOf: anEntity [

	^ self uniqueInstance nodeCritiquesOf: anEntity
]

{ #category : 'instance creation' }
ReCriticEngine class >> uniqueInstance [

	^ uniqueInstance ifNil: [ uniqueInstance := self new ]
]

{ #category : 'running' }
ReCriticEngine >> critiquesOf: anEntity [
	| rules critiques manifest builder |

	builder := TheManifestBuilder new.
	manifest := builder manifestOf: anEntity.

	rules := anEntity suitableRulesFrom: (ReRuleManager managerFor: anEntity).
	critiques := Set new.
	rules
		reject: [ :rule |
			manifest isNotNil and:
			[ anEntity banChecksForValidation
				anySatisfy: [ :banLevel |
					builder bansRule: rule for: banLevel ] ] ]
		thenDo: [ :rule |
			[ rule resetResult.
			  rule
				  check: anEntity
				  forCritiquesDo: [ :critic |
					  critiques add: critic ]
			] on: Error
			  do: [ :er |
				ReExceptionStrategy current
					handle: er
					about: anEntity
					forPropertiesDo: [ :prop |
						critiques add: prop ] ].
			Processor yield ].

	ReSystemAnnouncer uniqueInstance notifyEntity: anEntity criticizedWith: critiques.

	^ critiques
]

{ #category : 'running' }
ReCriticEngine >> nodeCritiquesOf: aMethod [
	"this method exists because we have rules that check
	ast nodes, but we display their critiques together with
	method critiques… And because we do not want to re-check
	the banned rules for exery node, I do in once for all
	the nodes of a method. I have to find a better solution to
	do this, but for thow the method will stay like this."

	| rules critiques manifest builder |
	builder := TheManifestBuilder new.
	manifest := builder manifestOf: aMethod.

	rules := (ReRuleManager managerFor: aMethod) nodeRules.
	critiques := Set new.
	rules := rules reject: [ :rule | manifest isNotNil and: [ aMethod banChecksForValidation anySatisfy: [ :banLevel | builder bansRule: rule for: banLevel ] ] ].
	rules do: [ :rule |
		(rule shouldCheckMethod: aMethod) ifTrue: [
			| ast |
			ast := aMethod ast.
			"for rewrite rules, we run every rule on a copy of the ast"
			rule isRewriteRule ifTrue: [ ast := ast copy ].
			ast nodesDo: [ :node |
				[
				rule check: node forCritiquesDo: [ :critique |
					critique sourceAnchor initializeEnitity: aMethod.
					critiques add: critique ] ]
					on: Error
					do: [ :er | ReExceptionStrategy current handle: er about: aMethod forPropertiesDo: [ :prop | critiques add: prop ] ].
				Processor yield ] ] ].

	ReSystemAnnouncer uniqueInstance notifyEntity: aMethod criticizedWith: critiques.

	^ critiques
]
