"
The subscription registry is a threadsafe storage for the subscriptions to an Announcer.

In Pharo, subscriptionsFor: protocol is not implemented.
This is because Announcer does not provide public access to its registery for encapsulation reasons.
(We do not want access to the announcer from action blocks to break encapsulation to other subscribers)
"
Class {
	#name : 'SubscriptionRegistry',
	#superclass : 'Object',
	#instVars : [
		'subscriptions',
		'monitor'
	],
	#category : 'Announcements-Core-Subscription',
	#package : 'Announcements-Core',
	#tag : 'Subscription'
}

{ #category : 'adding-removing' }
SubscriptionRegistry >> add: subscription [

	^ self protected: [
		subscriptions add: subscription ]
]

{ #category : 'announcing' }
SubscriptionRegistry >> deliver: anAnnouncement [

	| interestedSubscriptions |
	"using a copy, so subscribers can unsubscribe from announcer "

	subscriptions ifEmpty: [ ^ self ].
	self protected: [
		interestedSubscriptions := self subscriptionsHandling: anAnnouncement ].
	interestedSubscriptions ifEmpty: [ ^ self ].

	anAnnouncement prepareForDelivery.
	self deliver: anAnnouncement to: interestedSubscriptions
]

{ #category : 'private' }
SubscriptionRegistry >> deliver: anAnnouncement to: subs [

	^ self deliver: anAnnouncement to: subs startingAt: 1
]

{ #category : 'private' }
SubscriptionRegistry >> deliver: anAnnouncement to: subs startingAt: startIndex [

	startIndex to: subs size do: [ :index| | subscription |
		subscription := subs at: index.
		[ subscription deliver: anAnnouncement ]
			"Ensure delivery of remaining announcements"
			ifCurtailed: [
				self deliver: anAnnouncement to: subs startingAt: index + 1 ]]
]

{ #category : 'testing' }
SubscriptionRegistry >> handleSubscriberClass: eventClass [
	"Return true if the receiver has a callback subscribed for the event class"

	^ subscriptions anySatisfy: [ :sub |
		(sub subscriber class == eventClass) or:
			[ sub subscriber class includesBehavior: eventClass ] ]
]

{ #category : 'initialization' }
SubscriptionRegistry >> initialize [

	super initialize.
	monitor := Semaphore forMutualExclusion.
	self reset
]

{ #category : 'testing' }
SubscriptionRegistry >> isEmpty [

	^ subscriptions isEmpty
]

{ #category : 'accessing' }
SubscriptionRegistry >> numberOfSubscriptions [

	^ subscriptions size
]

{ #category : 'private' }
SubscriptionRegistry >> protected: aBlock [

	^ monitor critical: [ aBlock value ]
]

{ #category : 'adding-removing' }
SubscriptionRegistry >> remove: subscription [

	^ self protected: [
		(subscriptions remove: subscription ifAbsent: [ nil ])
			ifNotNil: [ :removed |
				removed unregister.
				removed ] ]
]

{ #category : 'adding-removing' }
SubscriptionRegistry >> removeSubscriber: subscriber [

	^ self protected: [ | toRemove |
		toRemove := subscriptions select: [ :subscription | subscription subscriber == subscriber ].
		toRemove do: [ :e | e unregister ].
		subscriptions removeAll: toRemove ]
]

{ #category : 'adding-removing' }
SubscriptionRegistry >> replace: subscription with: newOne [

	" Note that it will signal an error if subscription is not there "
	self protected: [
		subscriptions remove: subscription.
		subscriptions add: newOne
	].
	^ newOne
]

{ #category : 'initialization' }
SubscriptionRegistry >> reset [
	"subscriber -> subscriptions"

	| resetBlock |
	resetBlock := [
		subscriptions ifNotNil: [
			subscriptions do: [ :each | each unregister ] ].
		subscriptions := IdentitySet new ].
	monitor
		ifNil: [ resetBlock value ]
		ifNotNil: [ self protected: resetBlock ]
]

{ #category : 'accessing' }
SubscriptionRegistry >> subscriptions [

	^ subscriptions
]

{ #category : 'accessing' }
SubscriptionRegistry >> subscriptionsForClass: subscriberClass [
	"Return the list of subscription for a given class"

	^ Array streamContents: [ :s|
			subscriptions do: [:each|
				(each subscriber class == subscriberClass
				 or: [each subscriber class includesBehavior: subscriberClass])
					ifTrue: [ s nextPut: each subscriber ]]]
]

{ #category : 'accessing' }
SubscriptionRegistry >> subscriptionsHandling: anAnnouncement [

	^ Array streamContents: [ :s|
			subscriptions do: [:each|
				(each handlesAnnouncement: anAnnouncement)
					ifTrue: [ s nextPut: each ]]]
]

{ #category : 'iterating' }
SubscriptionRegistry >> subscriptionsOf: aSubscriber do: aBlock [
	| copy |

	self protected: [ copy := subscriptions copy ].

	copy do:
		[:subscription |
			subscription subscriber == aSubscriber
				ifTrue: [ aBlock value: subscription ]	]
]
