"
I am the root of the debug points, such as `BreakDebugPoint` and `WatchDebugPoint`. I change what happens when some code runs, without changing its source. I am installed on a `DebugPointTarget` (an AST node, or the accesses to a variable) through a `MetaLink`, and the link sends me `#hitWithContext:` each time that code runs. What I do then is given by my behaviors, the subclasses of `DebugPointBehavior`.

## Examples

```
DebugPoint exampleCount
```

## Design Rationale

- I use a metalink instead of editing the source: the method keeps the source its author wrote, and uninstalling the link gives back the original method.
- Behaviors are composed instead of subclassed, so a condition, a count or a script works with any kind of debug point. My subclasses only add what is specific to their kind: `BreakDebugPoint` signals a `Break`, and `WatchDebugPoint` records the value of its node.
- There are two kinds of behaviors. Check behaviors (`DebugPointCheckBehavior`, e.g. `ConditionBehavior`) decide whether I am hit. Side effect behaviors (`DebugPointMetaBehavior`, e.g. `CountBehavior`, `ScriptBehavior`, `TranscriptBehavior`) act when I am. Each kind runs in priority order, highest first.
- I forward the messages that I do not understand to my behaviors (`#doesNotUnderstand:`), so `aDebugPoint condition: 'x > 10'` sets the condition of my `ConditionBehavior`.

## Usage

1. Tools create me with `DebugPointManager class>>#installNew:on:withBehaviors:`, or with its variants for variables, such as `#installNew:inClass:onVariableAccessNamed:`. For example, `ClyAddBreakPointCommand` installs a `BreakDebugPoint` on the selected node. `DebugPointManager class>>#installDebugPoint:withBehaviors:` installs my link, adds me to `DebugPoint class>>#all`, adds my behaviors and announces `DebugPointAdded`.
2. The class variable `AllDebugPoints` keeps all the installed debug points. The Debug world menu enables, disables or removes all of them.
3. Each time the code runs, the link sends me `#hitWithContext:`. If I am disabled, nothing happens. Otherwise I announce `DebugPointHit`, save the context in my arguments, run my check behaviors, and run my side effect behaviors only if all the checks answer true.
4. While I am installed, users change me with `#enable`, `#disable`, `#addBehavior:`, `#removeBehavior:` or `#targetInstance:` (to be hit only when the receiver is a given object). Each change is announced with `DebugPointChanged`.
5. `#remove` uninstalls my link, removes my behaviors, removes me from `DebugPoint class>>#all` and announces `DebugPointRemoved`. `DebugPointManager` also removes me when my method is modified or removed, or when my class is removed.

I am mutable. My hits come from whichever process runs the instrumented code, and I do no locking.

## Implementation Notes

- `#link` is created lazily by `#metaLink`: it sends `#hitWithContext:` with the context as argument, and the method is recompiled when the link is installed.
- When I am disabled, my link stays installed: every run of the code still sends me `#hitWithContext:`.
- arguments: the values saved at each hit, such as `#context`, that my behaviors read with `#getArgument:`. They are overwritten at the next hit.
- properties: values that my behaviors keep after they are removed, e.g. the condition of a removed `ConditionBehavior`, so that it can be added again later.
- `DebugPoint class>>#allInstalledInMethod:` enumerates all the debug points, which is fast because there are rarely many of them.

## Invariants and Assumptions

- I have at most one behavior of each class: `#addBehavior:` answers the existing behavior of the same class instead of adding a second one.
"
Class {
	#name : 'DebugPoint',
	#superclass : 'Object',
	#instVars : [
		'name',
		'enabled',
		'checkBehaviors',
		'sideEffectBehaviors',
		'arguments',
		'properties',
		'target',
		'link'
	],
	#classVars : [
		'AllDebugPoints'
	],
	#category : 'DebugPoints-Base',
	#package : 'DebugPoints',
	#tag : 'Base'
}

{ #category : 'adding' }
DebugPoint class >> add: aDebugPoint [
	self all add: aDebugPoint.
]

{ #category : 'accessing' }
DebugPoint class >> all [
	^AllDebugPoints ifNil: [ AllDebugPoints := Set new. ]
]

{ #category : 'accessing' }
DebugPoint class >> allInstalledInMethod: aCompiledMethod [
	"We don't expect this code to be slow: there are rarely thousands of breakpoints installed in a running system. Therefore the enumerating of all links of all breakpoints should be quick because few breakpoints are involved. Future work could store install-time metadata in debug points to simplify this."
	^ self all select: [ :dp |
		  dp link nodes anySatisfy: [ :n |
			  n methodNode compiledMethod == aCompiledMethod method ] ]
]

{ #category : 'examples' }
DebugPoint class >> exampleCount [
	"Install a debug point that counts its hits on #exampleCountedMethod, run that method three times, remove the debug point and answer its count: 3."

	<example>
	| debugPoint |
	debugPoint := DebugPointManager
		              installNew: DebugPoint
		              on: (self class >> #exampleCountedMethod) ast
		              withBehaviors: { CountBehavior }.
	[ 3 timesRepeat: [ self exampleCountedMethod ] ] ensure: [
		debugPoint remove ].
	^ (debugPoint getBehavior: CountBehavior) count
]

{ #category : 'examples' }
DebugPoint class >> exampleCountedMethod [
	"I am the method on which #exampleCount installs its debug point."

	^ 3 + 4
]

{ #category : 'world menu' }
DebugPoint class >> menuCommandOn: aBuilder [

	<worldMenu>
	(aBuilder item: #'Remove all Debug Points')
		parent: #Debug;
		order: -2;
		help: 'Remove all the debug points of the image.';
		action: [ self removeAll ].

	(aBuilder item: #'Enable all Debug Points')
		parent: #Debug;
		order: -1;
		help: 'Enable all the debug points of the image.';
		action: [ self all do: #enable ].

	(aBuilder item: #'Disable all Debug Points')
		parent: #Debug;
		order: 0;
		help: 'Disable all the debug points of the image.';
		action: [ self all do: #disable ].
	aBuilder withSeparatorAfter
]

{ #category : 'removing' }
DebugPoint class >> remove: aDebugPoint [

	self all remove: aDebugPoint ifAbsent: [].
	
]

{ #category : 'removing' }
DebugPoint class >> removeAll [

	<script>
	self all copy do: #remove
]

{ #category : 'api' }
DebugPoint >> addBehavior: aDebugPointBehavior [
	"adding a new behavior"

	(self getBehavior: aDebugPointBehavior class) ifNotNil: [ :bh | ^ bh ].
	self behaviors add: aDebugPointBehavior.
	aDebugPointBehavior addToDebugPoint: self.
	aDebugPointBehavior debugPoint: self.
	DebugPointManager notifyDebugPointChanged: self
]

{ #category : 'adding' }
DebugPoint >> addCheckBehavior: aConditionBehavior [

	checkBehaviors add: aConditionBehavior
]

{ #category : 'adding' }
DebugPoint >> addSideEffectBehavior: aSideEffectBehavior [

	sideEffectBehaviors add: aSideEffectBehavior
]

{ #category : 'accessing' }
DebugPoint >> arguments [

	^ arguments ifNil: [ arguments := Dictionary new ]
]

{ #category : 'accessing' }
DebugPoint >> arguments: aDictionary [

	arguments := aDictionary
]

{ #category : 'accessing' }
DebugPoint >> behaviors [

	^ checkBehaviors , sideEffectBehaviors
]

{ #category : 'accessing' }
DebugPoint >> checkBehaviors [

	^ checkBehaviors
]

{ #category : 'protocol' }
DebugPoint >> disable [

	self enabled: false
]

{ #category : 'reflective operations' }
DebugPoint >> doesNotUnderstand: message [
	"forward not understood messages to behaviors, 'delegation complements composition' "
	<debuggerCompleteToSender>

	self behaviors do: [ :bh |
		(bh respondsTo: message selector) ifTrue: [
			^ bh
				  perform: message selector
				  withEnoughArguments: message arguments ] ].

	^ super doesNotUnderstand: message
]

{ #category : 'protocol' }
DebugPoint >> enable [

	self enabled: true
]

{ #category : 'accessing' }
DebugPoint >> enabled [

	^ enabled
]

{ #category : 'accessing' }
DebugPoint >> enabled: aBoolean [

	enabled := aBoolean.
	DebugPointManager notifyDebugPointChanged: self
]

{ #category : 'accessing' }
DebugPoint >> getArgument: aSymbol [

	^ self arguments at: aSymbol
]

{ #category : 'accessing' }
DebugPoint >> getBehavior: aBehaviorClass [

	^ self behaviors
		  detect: [ :bh | bh class = aBehaviorClass ]
		  ifNone: [ nil ]
]

{ #category : 'announcements' }
DebugPoint >> hitAnnouncementOn: aDebugPoint inContext: aContext [

	^ self target hitAnnouncementOn: aDebugPoint inContext: aContext
]

{ #category : 'api' }
DebugPoint >> hitWithContext: aContext [
	"executes side effect behaviors if and only if this debug point is enabled and if all check behaviors return true"

	<debuggerCompleteToSender>

	self enabled ifFalse: [ ^ false ].

	DebugPointManager notifyDebugPointHit: self inContext: aContext.

	self saveContext: aContext.
	(self checkBehaviors allSatisfy: [ :behavior | behavior execute ])
		ifFalse: [ ^ false ].
	self sideEffectBehaviors do: [ :behavior | behavior execute ].
	^ true
]

{ #category : 'initialization' }
DebugPoint >> initialize [

	enabled := true.
	checkBehaviors := SortedCollection sortUsing: [ :elem1 :elem2 |
		                  elem1 priority >= elem2 priority ].
	sideEffectBehaviors := SortedCollection sortUsing: [ :elem1 :elem2 |
		                       elem1 priority >= elem2 priority ]
]

{ #category : 'installing' }
DebugPoint >> install [

	self link ifNil: [ ^self ].
	self link uninstall.
	self target install: self link
]

{ #category : 'api' }
DebugPoint >> instanceVariable: aSlot accessStrategy: aSymbol [

	target := DebugPointInstanceVariableTarget new
		          instanceVariable: aSlot;
		          accessStrategy: aSymbol;
		          yourself.

	name := 'var_{1}_{2}' format: {
			        aSlot name.
			        aSymbol }
]

{ #category : 'accessing' }
DebugPoint >> link [

	^ link ifNil: [ link := self metaLink ]
]

{ #category : 'accessing' }
DebugPoint >> link: aMetaLink [

	link := aMetaLink
]

{ #category : 'default values' }
DebugPoint >> metaLink [

	^ MetaLink new
		  metaObject: self;
		  options: #( #+ optionCompileOnLinkInstallation );
		  selector: #hitWithContext:;
		  arguments: #( context )
]

{ #category : 'accessing' }
DebugPoint >> name [

	^ name ifNil: [ #Debugpoint ]
]

{ #category : 'accessing' }
DebugPoint >> name: aSymbol [

	name := aSymbol
]

{ #category : 'api' }
DebugPoint >> node: aNode [

	target := DebugPointNodeTarget new
		          node: aNode;
		          yourself
]

{ #category : 'accessing' }
DebugPoint >> nodes [

	^ self link nodes
]

{ #category : 'accessing' }
DebugPoint >> properties [

	^ properties ifNil: [ properties := Dictionary new ]
]

{ #category : 'removing' }
DebugPoint >> remove [

	self removeWithoutUninstall.
	self link ifNotNil: [ self link uninstall ]
]

{ #category : 'api' }
DebugPoint >> removeBehavior: aDebugPointBehaviorClass [
	"removing a behavior"

	| behavior |
	behavior := self getBehavior: aDebugPointBehaviorClass.
	behavior remove.
	behavior removeFromDebugPoint: self.
	DebugPointManager notifyDebugPointChanged: self
]

{ #category : 'removing' }
DebugPoint >> removeCheckBehavior: aCheckBehavior [

	checkBehaviors remove: aCheckBehavior
]

{ #category : 'removing' }
DebugPoint >> removeFromClass: aClass [
	"If the removed class is the class we target or one of its superclasses,
	then after that class is removed we have no reason to exist. We need to uninstall."

	(self targetClass = aClass or: [
		 self targetClass allSuperclasses includes: aClass ]) ifTrue: [
		self remove.
		^ self ].

	"We removed a aClass, but it is not our target class nor one of its superclasses.
	It is then one of its subclasses, we can continue to exist since the variable
	we target still exist in the target class.
	However, we need to remove the nodes of the removed class from our metalink"
	(self link nodes select: [ :n | n methodNode methodClass == aClass ])
		do: [ :n | self link removeNode: n ]
]

{ #category : 'removing' }
DebugPoint >> removeFromMethod: aMethod [
	"only used when editing methods with debug points"

	self target removeFromMethod: aMethod for: self
]

{ #category : 'removing' }
DebugPoint >> removeNode: aNode [

	self link removeNode: aNode
]

{ #category : 'removing' }
DebugPoint >> removeSideEffectBehavior: aSideEffectBehavior [

	sideEffectBehaviors remove: aSideEffectBehavior
]

{ #category : 'removing' }
DebugPoint >> removeWithoutUninstall [

	| nodes |
	nodes := self link nodes copy.
	self behaviors do: [ :bh | bh remove ].
	self class remove: self.
	DebugPointManager notifyDebugPointRemoved: self fromNodes: nodes
]

{ #category : 'scope' }
DebugPoint >> resetObjectScope [

	target := target resetObjectScope.
	self install
]

{ #category : 'api' }
DebugPoint >> saveContext: aContext [

	self arguments at: #context put: aContext
]

{ #category : 'scope' }
DebugPoint >> scope [

	^ self target scope
]

{ #category : 'scope' }
DebugPoint >> scopeString [

	^ self target scopeString
]

{ #category : 'accessing' }
DebugPoint >> sideEffectBehaviors [

	^ sideEffectBehaviors
]

{ #category : 'accessing' }
DebugPoint >> target [

	^ target
]

{ #category : 'description' }
DebugPoint >> targetClass [

	^ self target targetClass
]

{ #category : 'scope' }
DebugPoint >> targetInstance: anObject [

	target := self target beForObject: anObject.
	self install
]

{ #category : 'description' }
DebugPoint >> targetString [

	^ self target targetString
]

{ #category : 'accessing' }
DebugPoint >> type [

	^ #Debugpoint
]
