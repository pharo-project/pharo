"
An AnnouncerTest is a test class used to test Announcer.

Instance Variables
	announcer:		<Announcer>  the announcer to test

announcer
	- the announcer that is tested

"
Class {
	#name : 'AnnouncerTest',
	#superclass : 'TestCase',
	#instVars : [
		'announcer'
	],
	#category : 'Announcements-Core-Tests-Tests',
	#package : 'Announcements-Core-Tests',
	#tag : 'Tests'
}

{ #category : 'testing' }
AnnouncerTest class >> shouldInheritSelectors [
	^ true
]

{ #category : 'private' }
AnnouncerTest >> newAnnouncer [
	^ Announcer new
]

{ #category : 'running' }
AnnouncerTest >> setUp [
	super setUp.
	announcer := self newAnnouncer
]

{ #category : 'tests - subscribers' }
AnnouncerTest >> testAccessingSubscribers [

	| subscribers |
	subscribers := announcer subscriptionsForClass: self class.
	self assert: subscribers size equals: 0.

	announcer when: AnnouncementMockA do: [ nil ] for: self.
	announcer when: AnnouncementMockB do: [ nil ] for: self.
	subscribers := announcer subscriptionsForClass: self class.
	self assert: subscribers size equals: 2.

	subscribers do: [ :subscriber | announcer unsubscribe: subscriber ].

	subscribers := announcer subscriptionsForClass: self class.
	self assert: subscribers size equals: 0
]

{ #category : 'tests' }
AnnouncerTest >> testAnnounceClass [
	self assert: (announcer announce: AnnouncementMockA) class equals: AnnouncementMockA
]

{ #category : 'tests' }
AnnouncerTest >> testAnnounceInstance [
	| instance |
	instance := AnnouncementMockA new.
	self assert: (announcer announce: instance) equals: instance
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testAnnounceWorkWithinExceptionHandlerBlocks [
	|  found |

	announcer when: Announcement do: [ found := true ] for: self.

	[ NotFound signal ]
		on: NotFound
		do: [ announcer announce: Announcement new ].

	self assert: found
]

{ #category : 'tests' }
AnnouncerTest >> testAnnouncingReentrant [
	"Test that it is safe to announce when handling announcement,
	so announcer are reentrant"

	| bool ok |
	ok := bool := false.
	announcer
		when: Announcement
		do: [
			bool
				ifFalse: [
					bool := true.
					announcer announce: Announcement new ]
				ifTrue: [ ok := true ] ]
		for: self.

	announcer announce: Announcement new.
	self assert: ok
]

{ #category : 'tests' }
AnnouncerTest >> testConcurrentSuspendAllWhile [

	| p1Resume p2Resume p1End p2End p1 isSuspended1 p2 isSuspended2 |
	
	p1Resume := Semaphore new.
	p2Resume := Semaphore new.
	p1End := Semaphore new.
	p2End := Semaphore new.
	
	p1 := [ 
		isSuspended1 := announcer isSuspended.
		announcer suspendAllWhile: [ 
			p2Resume signal.
			p1Resume wait.].
			p1End signal.
		] fork .

	p2 := [ 
		isSuspended2 := announcer isSuspended.
		p2Resume wait.
		announcer suspendAllWhile: [ 
			p1Resume signal.
			p2Resume wait. ].
		p2End signal.
		
		] fork.
	
	p1End wait.
	p2Resume signal.
	p2End wait.

	self deny: isSuspended1.
	self assert: isSuspended2.
	self assert: announcer suspendedCount equals: 0.
	self deny: announcer isSuspended.	
]

{ #category : 'tests' }
AnnouncerTest >> testDelayAnnouncementsAfterNestedDoesNotDuplicateOrCorrupt [

	| delivered |
	delivered := OrderedCollection new.
	announcer
		when: AnnouncementMockB
		do: [ :ann | delivered add: ann parameter ]
		for: self.

	announcer delayAnnouncementsAfter: [
		1 to: 5 do: [ :i | announcer announce: (AnnouncementMockB with: i) ].
		announcer delayAnnouncementsAfter: [
			6 to: 10 do: [ :i | announcer announce: (AnnouncementMockB with: i) ].
			announcer delayAnnouncementsAfter: [
				11 to: 15 do: [ :i | announcer announce: (AnnouncementMockB with: i) ] ] ].
		16 to: 20 do: [ :i | announcer announce: (AnnouncementMockB with: i) ] ].

	self assert: delivered asArray equals: (1 to: 20) asArray.
	self deny: announcer isSuspended.
	self assert: (announcer instVarNamed: 'storedAnnouncements') isNil
]

{ #category : 'tests - subscribers' }
AnnouncerTest >> testHandleSubscriberClass [

	announcer when: AnnouncementMockA do: [ nil ] for: self.

	self assert: (announcer handleSubscriberClass: self class).
	self deny: (announcer handleSubscriberClass: AnnouncementMockA)
]

{ #category : 'tests' }
AnnouncerTest >> testNoArgBlock [
	"we are supposed to accept zero-argument blocks as actions "

	| counter |
	counter := nil.
	announcer when: AnnouncementMockA do: [ counter := 1 ] for: self.
	announcer announce: AnnouncementMockA new.
	self assert: counter equals: 1
]

{ #category : 'tests' }
AnnouncerTest >> testPreparationAnnouncementDelivery [
	| announcement |

	announcer when: AnnouncementMockC send: #value: to: [ :ann | #firstBlock ].
	announcer when: AnnouncementMockC send: #value: to: [ :ann | #lastBlock ].

	announcement := AnnouncementMockC new.
	announcer announce: announcement.
	self assert: announcement announcingCounter equals: 1.
	announcer announce: announcement.
	self assert: announcement announcingCounter equals: 2.
	announcement := announcer announce: AnnouncementMockC.
	self assert: announcement announcingCounter equals: 1
]

{ #category : 'tests' }
AnnouncerTest >> testPreparationAnnouncementDeliveryWhenNoSubscriptions [

	| instance |
	announcer when: AnnouncementMockA send: #value: to: [ :ann | ].

	instance := announcer announce: AnnouncementMockC.

	self assert: instance announcingCounter equals: 0
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testPreventDuring [

	| announcement instance |
	announcer when: AnnouncementMockA do: [ self fail ] for: self.
	announcer when: AnnouncementMockB do: [ :ann | announcement := ann ] for: self.

	announcer prevent: AnnouncementMockA during: [
		announcer announce: AnnouncementMockA.
		instance := announcer announce: AnnouncementMockB ].
	self assert: announcement equals: instance
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testSubscribeBlock [
	| announcement instance |
	announcer when: AnnouncementMockA do: [ :ann | announcement := ann ] for: self.
	announcement := nil.
	instance := announcer announce: AnnouncementMockA.
	self assert: announcement equals: instance.
	announcement := nil.
	instance := announcer announce: AnnouncementMockB.
	self assert: announcement isNil
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testSubscribeClassWithExclusion [
	| announcement instance |
	announcer
		when: AnnouncementMockB - AnnouncementMockC
		do: [ :ann | announcement := ann ]
		for: self.
	announcement := nil.
	instance := announcer announce: AnnouncementMockB.
	self assert: announcement equals: instance.
	announcement := nil.
	instance := announcer announce: AnnouncementMockC.
	self assert: announcement isNil
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testSubscribeOnSpecificAnnouncer [
	| announcement instance |
	announcer
		when: (AnnouncementMockB where: [ :ann | ann parameter = #expectedParam ])
		do: [ :ann | announcement := ann ]
		for: self.
	announcement := nil.
	instance := announcer announce: AnnouncementMockA.
	self assert: announcement equals: nil.
	announcement := nil.
	instance := announcer announce: AnnouncementMockB.
	self assert: announcement equals: nil.
	announcement := nil.
	instance := announcer announce: (AnnouncementMockB with: #wrongParam).
	self assert: announcement equals: nil.
	announcement := nil.
	instance := announcer
		announce: (AnnouncementMockB with: #expectedParam).
	self assert: announcement equals: instance.
	announcement := nil.
	instance := announcer
		announce: (AnnouncementMockC with: #expectedParam).
	self assert: announcement equals: instance
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testSubscribeSend [
	| announcement instance |
	announcer when: AnnouncementMockA send: #value: to: [ :ann | announcement := ann ].

	announcement := nil.
	instance := announcer announce: AnnouncementMockA.
	self assert: announcement equals: instance.

	announcement := nil.
	instance := announcer announce: AnnouncementMockB new.
	self assert: announcement isNil
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testSubscribeSet [
	| announcement instance |
	announcer
		when: AnnouncementMockA , AnnouncementMockC
		do: [ :ann | announcement := ann ]
		for: self.
	announcement := nil.
	instance := announcer announce: AnnouncementMockA.
	self assert: announcement equals: instance.
	announcement := nil.
	instance := announcer announce: AnnouncementMockB.
	self assert: announcement isNil.
	announcement := nil.
	instance := announcer announce: AnnouncementMockC.
	self assert: announcement equals: instance
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testSubscribeSetWithExclusion [
	| announcement instance |
	announcer
		when: (AnnouncementMockA , AnnouncementMockB) - AnnouncementMockC
		do: [ :ann | announcement := ann ]
		for: self.
	announcement := nil.
	instance := announcer announce: AnnouncementMockA.
	self assert: announcement equals: instance.
	announcement := nil.
	instance := announcer announce: AnnouncementMockB.
	self assert: announcement equals: instance.
	announcement := nil.
	instance := announcer announce: AnnouncementMockC.
	self assert: announcement isNil
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testSubscribeSetWithExclusionOfMultipleAnnouncements [
	| announcement instance |
	announcer
		when:
			(AnnouncementMockA , AnnouncementMockB) - AnnouncementMockC
				- AnnouncementMockA
		do: [ :ann | announcement := ann ]
		for: self.
	announcement := nil.
	instance := announcer announce: AnnouncementMockA.
	self assert: announcement isNil.
	announcement := nil.
	instance := announcer announce: AnnouncementMockB.
	self assert: announcement equals: instance.
	announcement := nil.
	instance := announcer announce: AnnouncementMockC.
	self assert: announcement isNil
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testSubscribeSetWithExclusionOfSetItem [
	| announcement instance |
	announcer
		when: (AnnouncementMockA , AnnouncementMockC) - AnnouncementMockA
		do: [ :ann | announcement := ann ]
		for: self.
	announcement := nil.
	instance := announcer announce: AnnouncementMockA.
	self assert: announcement isNil.
	announcement := nil.
	instance := announcer announce: AnnouncementMockC.
	self assert: announcement equals: instance
]

{ #category : 'tests - subscribing' }
AnnouncerTest >> testSubscribeSubclass [
	| announcement instance |
	announcer when: AnnouncementMockB do: [ :ann | announcement := ann ] for: self.
	announcement := nil.
	instance := announcer announce: AnnouncementMockA.
	self assert: announcement isNil.
	announcement := nil.
	instance := announcer announce: AnnouncementMockB.
	self assert: announcement equals: instance.
	announcement := nil.
	instance := announcer announce: AnnouncementMockC.
	self assert: announcement equals: instance
]

{ #category : 'tests - subscribers' }
AnnouncerTest >> testSubscribersForClass [
	| subscribers mockA mockB |
	self assert: announcer numberOfSubscriptions equals: 0.

	mockA := AnnouncerSubscriberMockA new.
	mockA announcer: announcer.
	mockB := AnnouncerSubscriberMockB new.
	mockB announcer: announcer.
	mockA registerEvents.
	mockB registerEvents.

	self assert: announcer numberOfSubscriptions > 0.
	subscribers := announcer subscriptionsForClass: AnnouncerSubscriberMockA.
	"AnnouncerSubscriberMockB inherits AnnouncerSubscriberMockA"
	self assert: subscribers size equals: 2.
	subscribers := announcer subscriptionsForClass: AnnouncerSubscriberMockB.
	self assert: subscribers size equals: 1.
	subscribers := announcer subscriptionsForClass: self class.
	self assert: subscribers size equals: 0
]

{ #category : 'tests' }
AnnouncerTest >> testSuspendAllWhile [

	| value |
	value := 42.

	announcer suspendAllWhile: [
		announcer
			when: AnnouncementMockA do: [ value := value + 1 ] for: self;
			announce: AnnouncementMockA ].

	self assert: value equals: 42. "The answer is always 42 :)"

	announcer announce: AnnouncementMockA.

	self assert: value equals: 43
]

{ #category : 'tests' }
AnnouncerTest >> testSuspendAllWhileStoring [

	| stored |
	stored := announcer suspendAllWhileStoring: [ announcer announce: AnnouncementMockA ].

	self assert: stored size equals: 1.
	self assert: (stored at: 1) equals: AnnouncementMockA
]

{ #category : 'tests' }
AnnouncerTest >> testSuspendAllWhileStoringNested [

	| stored inner |
	stored := announcer suspendAllWhileStoring: [
		announcer announce: AnnouncementMockA.
		inner := announcer suspendAllWhileStoring: [ announcer announce: AnnouncementMockB ] ].

	self assert: inner asArray equals: { AnnouncementMockB }.
	self assert: stored asArray equals: { AnnouncementMockA. AnnouncementMockB }
]

{ #category : 'tests' }
AnnouncerTest >> testSymbolIdentifier [
	| passed |
	passed := false.

	[announcer
		when: #FOO send: #bar to: nil;
		announce: #FOO ]
		on: MessageNotUnderstood
		do: [ :ex | passed := (ex message selector = #bar). ].

	self assert: passed
]

{ #category : 'tests' }
AnnouncerTest >> testTwoArgBlock [
	"we are supposed to accept two-argument blocks as actions "

	| flag |
	flag := false.
	announcer
		when: AnnouncementMockA
		do: [ :ann :announcer2 | flag := announcer2 == announcer ]
		for: self.
	announcer announce: AnnouncementMockA new.
	self assert: flag
]

{ #category : 'tests - unsubscribing' }
AnnouncerTest >> testUnsubscribeBlock [
	| announcement |
	announcer when: AnnouncementMockA do: [ :ann | announcement := ann ] for: self.
	announcer unsubscribe: self.
	announcement := nil.
	announcer announce: AnnouncementMockA new.
	self assert: announcement isNil
]

{ #category : 'tests - unsubscribing' }
AnnouncerTest >> testUnsubscribeSend [
	| announcement receiver |
	announcer when: AnnouncementMockA send: #value: to: (receiver := [ :ann | announcement := ann ]).
	announcer unsubscribe: receiver.

	announcement := nil.
	announcer announce: AnnouncementMockA new.
	self assert: announcement isNil
]

{ #category : 'tests - unsubscribing' }
AnnouncerTest >> testUnsubscribeSet [
	| announcement |
	announcer
		when: AnnouncementMockA , AnnouncementMockB
		do: [ :ann | announcement := ann ]
		for: self.
	announcer unsubscribe: self.
	announcement := nil.
	announcer announce: AnnouncementMockA new.
	self assert: announcement isNil.
	announcement := nil.
	announcer announce: AnnouncementMockB new.
	self assert: announcement isNil
]
