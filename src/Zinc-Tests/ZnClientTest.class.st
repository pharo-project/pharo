Class {
	#name : 'ZnClientTest',
	#superclass : 'TestCase',
	#category : 'Zinc-Tests',
	#package : 'Zinc-Tests'
}

{ #category : 'tests' }
ZnClientTest >> testConnectionClose [
	self withServerDo: [ :server | | client |
		server onRequestRespond: [ :request |
			(ZnResponse ok: (ZnEntity textCRLF: 'OK'))
				setConnectionClose;
				yourself ].
		client := ZnClient new.
		client url: server localUrl.
		client get.
		self assert: client isSuccess.
		self deny: client isConnected.
		self assert: client connection isNil ]
]

{ #category : 'tests' }
ZnClientTest >> testConnectionCloseOnReuseTimeout [
	| client firstSocket secondSocket|
	client := ZnClient new.
	client connectionReuseTimeout: 0.
	self withServerDo: [ :server |
		client
			url: server localUrl;
			get.
		firstSocket := client connection.
		client get.
		secondSocket := client connection.
		self assert: (firstSocket = secondSocket) not.
		self deny: firstSocket isConnected.
		firstSocket close.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testConstruction [
	| client |
	(client := ZnClient new)
		http;
		host: 'www.example.com';
		port: 8080;
		addPath: 'foo';
		addPath: 'a space';
		addPath: 'file.txt';
		queryAt: 'key' put: '123456';
		headerAt: 'X-token' put: 'ABCDEF'.
	self assert: client request url host equals: 'www.example.com'.
	self assert: client request url port equals: 8080.
	self assert: client request url pathQueryFragmentPrintString equals: '/foo/a%20space/file.txt?key=123456'.
	self assert: (client request headers at: 'X-token') equals: 'ABCDEF'
]

{ #category : 'tests' }
ZnClientTest >> testContentReader [

	| client result |
	self withServerDo: [ :server |
		server onRequestRespond: [ :request | ZnResponse ok: (ZnEntity text: 'BE') ].
		result := (client := ZnClient new)
			          url: server localUrl;
			          contentReader: [ :entity | entity contents reversed ];
			          get.
		self assert: result equals: 'EB'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testCookies [
	| client |
	self
		withServerDo: [ :server |
			server
				onRequestRespond: [ :request |
					| cookie1 cookie2 response |
					cookie1 := request cookies detect: [ :each | each name = 'x' ] ifNone: [ ZnCookie name: 'x' value: '0' ].
					cookie2 := request cookies detect: [ :each | each name = 'y' ] ifNone: [ ZnCookie name: 'y' value: '100' ].
					cookie1 value: (cookie1 value asInteger + 1) asString.
					cookie2 value: (cookie2 value asInteger + 2) asString.
					response := ZnResponse ok: (ZnEntity text: 'OK').
					response
						addCookie: cookie1;
						addCookie: cookie2.
					response ].
			client := ZnClient new
				url: server localUrl;
				yourself.
			self assert: (client session cookieJar cookieAt: 'x' forUrl: client request url) isNil.
			self assert: (client session cookieJar cookieAt: 'y' forUrl: client request url) isNil.
			client get.
			self assert: client isSuccess.
			self assert: (client session cookieJar cookieAt: 'x' forUrl: client request url) value equals: '1'.
			self assert: (client session cookieJar cookieAt: 'y' forUrl: client request url) value equals: '102'.
			client get.
			self assert: client isSuccess.
			self assert: (client session cookieJar cookieAt: 'x' forUrl: client request url) value equals: '2'.
			self assert: (client session cookieJar cookieAt: 'y' forUrl: client request url) value equals: '104'.
			client close ]
]

{ #category : 'tests' }
ZnClientTest >> testCustomUserAgentString [
	self withServerDo: [ :server | | client |
		"change ZnClient's local options"
		(client := ZnClient new)
			withOptions: [ :options |
				options at: #userAgentString put: 'foobar client' ];
			url: server localUrl;
			addPathSegment: #echo;
			get;
			close.
		self assert: (client contents includesSubstring: 'foobar client').
		"dynamically change an option starting from the global default"
		ZnOptions globalDefault clone
			at: #userAgentString put: 'foobar client';
			during: [
				(client := ZnClient new)
					url: server localUrl;
					addPathSegment: #echo;
					get;
					close.
				self assert: (client contents includesSubstring: 'foobar client') ].
		"dynamically change an option starting from the local options"
		client := ZnClient new.
		client localOptions clone
			at: #userAgentString put: 'foobar client';
			during: [
				(client := ZnClient new)
					url: server localUrl;
					addPathSegment: #echo;
					get;
					close.
				self assert: (client contents includesSubstring: 'foobar client') ].
		 ]
]

{ #category : 'tests' }
ZnClientTest >> testDownloadSmallHTML [
	self withServerDo: [ :server |
		| url fileName client |
		url := server localUrl / #small.
		fileName := url pathSegments last.
		ZnFileSystemUtils deleteIfExists: fileName.
		[
			"First download to a directory"
			(client := ZnClient new)
				url: url;
				downloadTo: ZnFileSystemUtils defaultDirectoryPath.
			self assert: client isSuccess.
			self assert: client response contentType equals: ZnMimeType textHtml.
			ZnFileSystemUtils
				readStreamFor: fileName
				do: [ :stream | self assert: (stream upToEnd includesSubstring: 'Small') ].
			ZnFileSystemUtils deleteIfExists: fileName.
			"Second download to an explicitly named file"
			client
				url: url;
				downloadTo: fileName.
			self assert: client isSuccess.
			self assert: client response contentType equals: ZnMimeType textHtml.
			ZnFileSystemUtils
				readStreamFor: fileName
				do: [ :stream | self assert: (stream upToEnd includesSubstring: 'Small') ].
			client close ]
			ensure: [ ZnFileSystemUtils deleteIfExists: fileName ] ]
]

{ #category : 'tests' }
ZnClientTest >> testGetAfterPost [
	self withServerDo: [ :server | | client |
		server onRequestRespond: [ :request |
			request uri firstPathSegment = 'one'
				ifTrue: [
					(request method = #POST and: [ request hasEntity ])
						ifTrue: [ ZnResponse ok: (ZnEntity text: 'OK for one') ]
						ifFalse: [ ZnResponse badRequest: request ] ]
				ifFalse: [
					request uri firstPathSegment = 'two'
						ifTrue: [
							(request method = #GET and: [ request hasEntity not ])
								ifTrue: [ ZnResponse ok: (ZnEntity text: 'OK for two') ]
								ifFalse: [ ZnResponse badRequest: request ] ]
		 				ifFalse: [ ZnResponse notFound: request uri ] ] ].
		(client := ZnClient new)
			autoResetEntityMethods: #(HEAD DELETE GET);
			url: server localUrl;
			url: 'one';
			entity: (ZnEntity text: 'One two three');
			post.
		self assert: client isSuccess.
		self assert: client contents equals: 'OK for one'.
		client
			url: 'two';
			get.
		self assert: client isSuccess.
		self assert: client contents equals: 'OK for two'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testGetForm [
	| client |
	self withServerDo: [ :server |
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'echo';
			formAt: 'username' put: 'john';
			formAdd: 'password' -> 'secret';
			get.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'john').
		self assert: (client contents includesSubstring: 'secret') ]
]

{ #category : 'tests' }
ZnClientTest >> testGetLargeWideStringHTML [
	| client text |
	text := '<html>{1}<h1>Czech in Czech is {2}e{3}tina.</h1>{1}</html>'
		format: {
			String new: ZnUtils streamingBufferSize withAll: $X.
			269 asCharacter.
			353 asCharacter }.
	self assert: text isWideString.
	self withServerDo: [ :server |
		server onRequestRespond: [ :request | ZnResponse ok: (ZnEntity html: text) ].
		(client := ZnClient new)
			get: server localUrl.
		self assert: client isSuccess.
		self assert: client response contents equals: text.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testGetSmallHTML [
	self withServerDo: [ :server |
		| client |
		(client := ZnClient new)
			url: server localUrl / #small;
			get.
		self assert: client isSuccess.
		self assert: client isContentTypeAcceptable.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: (client contents includesSubstring: 'Small').
		self assert: client isConnected.
		client close.
		self deny: client isConnected ]
]

{ #category : 'tests' }
ZnClientTest >> testGetSmallHTMLBinary [
	self withServerDo: [ :server |
		| client html bytes |
		(client := ZnClient new)
			url: server localUrl / #small;
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: (client contents includesSubstring: 'Small').
		html := client contents.
		self assert: html isString.

		client
			beBinary;
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		bytes := client contents.
		self deny: bytes isString.
		self assert: bytes utf8Decoded equals: html.

		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testGetSmallHTMLOneShot [
	self withServerDo: [ :server |
		| client |
		(client := ZnClient new)
			beOneShot;
			url: server localUrl / #small;
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: (client contents includesSubstring: 'Small').
		self deny: client isConnected ]
]

{ #category : 'tests' }
ZnClientTest >> testGetSmallHTMLStreaming [
	self withServerDo: [ :server |
		| client result contents |
		result := (client := ZnClient new)
			url: server localUrl / #small;
			streaming: true;
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: result isStream.
		self assert: client entity stream equals: result.
		contents := ZnUTF8Encoder new decodeBytes: result upToEnd.
		self assert: (contents includesSubstring: 'Small').
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testGetSmallHTMLTwice [
	self withServerDo: [ :server |
		| client url |
		url := server localUrl / #small.
		(client := ZnClient new)
			url: url;
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: (client contents includesSubstring: 'Small').
		client
			url: url pathPrintString;
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: (client contents includesSubstring: 'Small').
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testGetSmallHTMLUrlConstruction [
	self withServerDo: [ :server |
		| client url |
		url := server localUrl / #small.
		(client := ZnClient new)
			http;
			host: url host;
			port: url port;
			path: url pathPrintString;
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: (client contents includesSubstring: 'Small').
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testGetStreamingConnectionClose [
	self withServerDo: [ :server |
		| client result contents |
		server onRequestRespond: [ :request |
			(ZnResponse ok: (ZnEntity textCRLF: 'OK'))
				setConnectionClose;
				yourself ].
		result := (client := ZnClient new)
			url: server localUrl;
			streaming: true;
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textPlain.
		self assert: result isStream.
		self assert: client entity stream equals: result.
		contents := result upToEnd utf8Decoded.
		self assert: (contents includesSubstring: 'OK').
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testGetWideStringHTML [
	| client text |
	text := '<html><h1>Czech is in Czech {1}e{2}tina.</h1></html>' format: { 269 asCharacter. 353 asCharacter}.
	self assert: text isWideString.
	self withServerDo: [ :server |
		server onRequestRespond: [ :request | ZnResponse ok: (ZnEntity html: text) ].
		(client := ZnClient new)
			get: server localUrl.
		self assert: client isSuccess.
		self assert: client response contents equals: text.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testHeadSmallHTML [
	| client |
	self withServerDo: [ :server |
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'echo';
			head.
		self assert: client isSuccess.
		self assert: client response contentLength > 0.
		self assert: client response hasEntity not.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testIfFailNonExistingHost [
	| client |
	"Note that when there is an HTTP proxy set, there will be no direct Error"
	(client := ZnClient new)
		beOneShot;
		url: 'http://unknown-stfx.eu';
		ifFail: [ : exception |
			^ self assert: (exception isKindOf: NetworkError) | (exception isKindOf: ZnHttpUnsuccessful) ];
		get.
	self assert: client isSuccess not.
	client
		enforceHttpSuccess: true;
		get.
	self fail
]

{ #category : 'tests' }
ZnClientTest >> testIfFailNotFound [
	self withServerDo: [ :server |
		| client |
		(client := ZnClient new)
			beOneShot;
			url: server localUrl / 'non-existing';
			ifFail: [ :exception |
				^ self assert: (exception isKindOf: ZnHttpUnsuccessful) ];
			get.
		self assert: client isSuccess not.
		client
			enforceHttpSuccess: true;
			get.
		self fail ]
]

{ #category : 'tests' }
ZnClientTest >> testIfFailWrongType [
	self withServerDo: [ :server |
		| client |
		(client := ZnClient new)
			beOneShot;
			accept: ZnMimeType imagePng;
			enforceAcceptContentType: true;
			url: server localUrl / #small;
			ifFail: [ :exception |
				^ self assert: (exception isKindOf: ZnUnexpectedContentType) ];
			get.
		self fail ]
]

{ #category : 'tests' }
ZnClientTest >> testIfModifiedSinceNotModified [
	self withServerDo: [ :server |
		| client response |
		server onRequestRespond: [ :request |
			(request headers includesKey: 'If-Modified-Since')
				ifTrue: [ ZnResponse notModified ]
				ifFalse: [ ZnResponse ok: (ZnEntity html: '<html><body>Small</body></html>') ] ].
		(client := ZnClient new)
			host: server localUrl host;
			port: server localUrl port.
		[
			response := client
				url: '/small.html';
				setIfModifiedSince: (Date year: 2012 month: 9 day: 1);
				get;
				response.
			self assert: response isNotModified.
			self assert: response hasEntity not ] ensure: [ client close ] ]
]

{ #category : 'tests' }
ZnClientTest >> testJsonRESTGet [
	| client |
	self class environment at: #STONJSON ifAbsent: [ ^ self skip ].
	self withServerDo: [ :server |
		server onRequestRespond: [ :request |
			request method = #GET
				ifTrue: [ ZnResponse ok: (ZnEntity json: '{"name":"pi","symbol":"π","value":3.141592653589793}') ]
				ifFalse: [ ZnResponse badRequest: request ] ].
		(client := ZnClient new)
			forJsonREST;
			get: server localUrl.
		self assert: client isSuccess.
		self assert: (client contents at: 'name') equals: 'pi'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testJsonRESTPost [
	| client |
	self class environment at: #STONJSON ifAbsent: [ ^ self skip ].
	self withServerDo: [ :server |
		server onRequestRespond: [ :request |
			request method = #POST
				ifTrue: [
					self assert: request contentType equals: ZnMimeType applicationJson.
					ZnResponse ok: request entity ]
				ifFalse: [ ZnResponse badRequest: request ] ].
		(client := ZnClient new)
			forJsonREST;
			post: server localUrl contents: { #foo->1. #bar->'Test' } asDictionary.
		self assert: client isSuccess.
		self assert: (client contents at: 'foo') equals: 1.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testLogging [
	self withServerDo: [ :server |
		| client logEventCollection count |
		server logLevel: 0.
		logEventCollection := OrderedCollection new.
		ZnLogEvent announcer
			when: ZnLogEvent do: [ :event | logEventCollection add: event ] for: self.
		[
			(client := ZnClient new)
				clientId: #C1;
				beOneShot.
			client get: server localUrl / #small.
			client close.
			count := ZnLogEvent announcer numberOfSubscriptions.
			ZnLogEvent announcer unsubscribe: self.
			self assert: ZnLogEvent announcer numberOfSubscriptions equals: count - 1.
			self deny: logEventCollection isEmpty.
			self assert: logEventCollection anyOne clientId equals: #C1 ]
			ensure: [ ZnLogEvent announcer unsubscribe: self ] ]
]

{ #category : 'tests' }
ZnClientTest >> testOptions [
	| client |
	self withServerDo: [ :server |
		server onRequestRespond: [ :request |
			request method = #OPTIONS
				ifTrue: [ | response |
					response := ZnResponse noContent.
					response headers at: #Allow put: 'GET, HEAD'.
					response ]
				ifFalse: [ ZnResponse badRequest: request ] ].
		(client := ZnClient new)
			options: server localUrl.
		self assert: client isSuccess.
		self deny: client response hasEntity.
		self assert: (client response headers at: #Allow) equals: 'GET, HEAD'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testPatch [
	| client |
	self withServerDo: [ :server |
		server onRequestRespond: [ :request |
			request method = #PATCH
				ifTrue: [| response |
					response := ZnResponse noContent.
					response headers at: #Etag put: '"e0023aa4f"'.
					response]
				ifFalse: [ ZnResponse badRequest: request ] ].
		(client := ZnClient new)
			patch: server localUrl contents: 'Some data as text'.
		self assert: client isSuccess.
		self deny: client response hasEntity.
		self assert: (client response headers at: #Etag) equals: '"e0023aa4f"'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testPostForm [
	| client |
	self withServerDo: [ :server |
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'echo';
			formAt: 'username' put: 'john';
			formAdd: 'password' -> 'secret';
			post.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'john').
		self assert: (client contents includesSubstring: 'secret') ]
]

{ #category : 'tests' }
ZnClientTest >> testPostMultipart [
	| client filename |
	ZnFileSystemUtils deleteIfExists: 'testPostMultiPart.txt'.
	filename := ZnFileSystemUtils fullNameFor: 'testPostMultiPart.txt'.
	ZnFileSystemUtils writeStreamFor: filename do: [ :stream | stream nextPutAll: '0123456789' ].
	self withServerDo: [ :server |
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'echo';
			addPart: (ZnMimePart fieldName: 'username' value: 'john');
			addPart: (ZnMimePart fieldName: 'foo' entity: (ZnEntity text: '123'));
			addPart: (ZnMimePart fieldName: 'file' fileNamed: filename);
			post.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'multipart') ].
	ZnFileSystemUtils deleteIfExists: 'testPostMultiPart.txt'
]

{ #category : 'tests' }
ZnClientTest >> testPostMultipartBinary [
	| client filename |
	ZnFileSystemUtils deleteIfExists: 'testPostMultiPart.bin'.
	filename := ZnFileSystemUtils fullNameFor: 'testPostMultiPart.bin'.
	ZnFileSystemUtils binaryWriteStreamFor: filename do: [ :stream | stream nextPutAll: #[0 1 2 3 4 5 6 7 8 9] ].
	self withServerDo: [ :server |
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'echo';
			addPart: (ZnMimePart fieldName: 'username' value: 'john');
			addPart: (ZnMimePart fieldName: 'foo' entity: (ZnEntity bytes: #[1 2 3]));
			addPart: (ZnMimePart fieldName: 'file' fileNamed: filename);
			post.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'multipart') ].
	ZnFileSystemUtils deleteIfExists: 'testPostMultiPart.bin'
]

{ #category : 'tests' }
ZnClientTest >> testPostMultipartNonASCII [
	| client filename |
	ZnFileSystemUtils deleteIfExists: 'testPostMultiPart.txt'.
	filename := ZnFileSystemUtils fullNameFor: 'testPostMultiPart.txt'.
	ZnFileSystemUtils writeStreamFor: filename do: [ :stream | stream nextPutAll: 'Ελλάδα' ].
	self withServerDo: [ :server |
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'echo';
			addPart: (ZnMimePart fieldName: 'username' value: 'john');
			addPart: (ZnMimePart fieldName: 'foo' entity: (ZnEntity text: '123'));
			addPart: (ZnMimePart fieldName: 'file' fileNamed: filename);
			post.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'multipart') ].
	ZnFileSystemUtils deleteIfExists: 'testPostMultiPart.txt'
]

{ #category : 'tests' }
ZnClientTest >> testPostTwice [
	| client |
	self withServerDo: [ :server |
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'echo';
			contents: 'Foo bar!';
			post.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'Foo bar!').
		client
			contents: 'Another one ?';
			post.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'Another one ?').
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testPrepareRedirectStripsAuthorizationOnCrossHostAndSchemeDowngrade [

	| client |
	client := ZnClient new.
	client url: 'https://api.example.com:8443/v1/secret'.
	client setBearerAuthentication: 'top-secret'.
	client request setCookie: 'sid=secure-only'.
	client instVarNamed: 'response' put: (ZnResponse redirect: 'https://other.example.com/landing').
	client prepareRedirect.
	self assert: (client request headers at: 'Authorization' ifAbsent: [ nil ]) isNil.
	self assert: (client request headers at: 'Cookie' ifAbsent: [ nil ]) isNil.
	self assert: client request url host equals: 'other.example.com'.
	self assert: client request url port equals: 443.

	client := ZnClient new.
	client url: 'https://api.example.com/v1/secret'.
	client setBearerAuthentication: 'top-secret'.
	client request setCookie: 'sid=secure-only'.
	client instVarNamed: 'response' put: (ZnResponse redirect: 'http://api.example.com/v1/secret').
	client prepareRedirect.
	self assert: (client request headers at: 'Authorization' ifAbsent: [ nil ]) isNil.
	self assert: (client request headers at: 'Cookie' ifAbsent: [ nil ]) isNil.
	self assert: client request url scheme equals: #http
]

{ #category : 'tests' }
ZnClientTest >> testPrepareRequest [
	| client |
	self withServerDo: [ :server |
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'echo';
			prepareRequest: [ :request | request setAuthorization: 'my-signature' ];
			get.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'my-signature').
		client
			url: server localUrl;
			addPath: 'echo';
			get.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'my-signature').
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testProgress [
	"[ :bar |
		bar title: 'Downloading Sources...'.
		[
			ZnClient new
				url: 'http://files.pharo.org/sources/PharoV30.sources';
				signalProgress: true;
				downloadTo: FileLocator temp ]
			on: HTTPProgress
			do: [ :progress |
				progress isEmpty ifFalse: [ bar current: progress percentage ].
				progress resume ] ] asJob run."

	self withServerDo: [ :server |
		self
			should: [
				ZnClient new
					beOneShot;
					signalProgress: true;
					get: server localUrl / #small ]
			raise: HTTPProgress ]
]

{ #category : 'tests' }
ZnClientTest >> testProgressNoIfFail [
	self withServerDo: [ :server |
		self
			should: [
				ZnClient new
					beOneShot;
					signalProgress: true;
					ifFail: [ self fail ];
					get: server localUrl / #small ]
			raise: HTTPProgress ]
]

{ #category : 'tests' }
ZnClientTest >> testRedirect [
	self withServerDo: [ :server | | client response target |
		server onRequestRespond: [ :request |
			request uri firstPathSegment = 'one'
				ifTrue: [ ZnResponse redirect: 'two' ]
				ifFalse: [
					request uri firstPathSegment = 'two'
						ifTrue: [ ZnResponse ok: (ZnEntity text: 'OK!') ]
						ifFalse: [ ZnResponse notFound: request uri ] ] ].
		target := server localUrl / 'one'.
		client := ZnClient new url: target.
		client get.
		self assert: client isSuccess.
		self assert: client contents equals: 'OK!'.
		client
			close;
			maxNumberOfRedirects: 0;
			url: target.
		self should: [ client get ] raise: ZnTooManyRedirects.
		client close.
		response := [
			ZnClient new
				beOneShot;
				maxNumberOfRedirects: 0;
				get: target;
				response ] on: ZnTooManyRedirects do: [ :exception | exception resume: #doNotRetry ].
		self assert: response isRedirect ]
]

{ #category : 'tests' }
ZnClientTest >> testRedirectAuthorizationPolicyAcrossOrigins [

	self withServerDo: [ :originServer |
		self withServerDo: [ :otherServer |
			| sameOriginAuth sameOriginCookie crossOriginAuth crossOriginCookie client |
			sameOriginAuth := nil.
			sameOriginCookie := nil.
			crossOriginAuth := nil.
			crossOriginCookie := nil.
			originServer onRequestRespond: [ :request |
				request uri firstPathSegment = 'same-start'
					ifTrue: [ ZnResponse redirect: '/same-end' ]
					ifFalse: [
						request uri firstPathSegment = 'same-end'
							ifTrue: [
								sameOriginAuth := request headers at: 'Authorization' ifAbsent: [ nil ].
								sameOriginCookie := request headers at: 'Cookie' ifAbsent: [ nil ].
								ZnResponse ok: (ZnEntity text: 'same-ok') ]
							ifFalse: [
								ZnResponse redirect: (otherServer localUrl addPathSegment: 'cross-end'; yourself) ] ] ].
			otherServer onRequestRespond: [ :request |
				crossOriginAuth := request headers at: 'Authorization' ifAbsent: [ nil ].
				crossOriginCookie := request headers at: 'Cookie' ifAbsent: [ nil ].
				ZnResponse ok: (ZnEntity text: 'cross-ok') ].

			client := ZnClient new.
			client
				url: originServer localUrl;
				addPathSegment: 'same-start';
				setBearerAuthentication: 'secret-token';
				headerAt: 'Cookie' put: 'sid=origin-secret';
				get.
			self assert: client contents equals: 'same-ok'.
			self assert: sameOriginAuth equals: 'Bearer secret-token'.
			self assert: sameOriginCookie equals: 'sid=origin-secret'.
			client close.

			client := ZnClient new.
			client
				url: originServer localUrl;
				addPathSegment: 'cross-start';
				setBearerAuthentication: 'secret-token';
				headerAt: 'Cookie' put: 'sid=origin-secret';
				get.
			self assert: client contents equals: 'cross-ok'.
			self assert: crossOriginAuth isNil.
			self assert: crossOriginCookie isNil.
			client close ] ]
]

{ #category : 'tests' }
ZnClientTest >> testRedirectDontFollow [
	self withServerDo: [ :server | | client target |
		server onRequestRespond: [ :request |
			request uri firstPathSegment = 'one'
				ifTrue: [ ZnResponse redirect: 'two' ]
				ifFalse: [ ZnResponse notFound: request uri ] ].
		target := server localUrl / 'one'.
		(client := ZnClient new)
			dontFollowRedirects;
			get: target.
		self assert: client response isRedirect.
		client
			enforceHttpSuccess: true;
			get: target.
		self assert: client response isRedirect.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testRedirectWithCookies [
	self withServerDo: [ :server | | client cookie |
		server onRequestRespond: [ :request |
			request uri firstPathSegment = 'one'
				ifTrue: [
					(ZnResponse redirect: 'two')
						addCookie: (ZnCookie name: 'session' value: '123456');
						yourself ]
				ifFalse: [
					cookie := request cookies detect: [ :each | each name = 'session' ] ifNone: [ nil ].
					(request uri firstPathSegment = 'two' and: [ cookie isNotNil and: [ cookie value = '123456' ] ])
						ifTrue: [ ZnResponse ok: (ZnEntity text: 'OK!') ]
		 				ifFalse: [ ZnResponse badRequest: request ] ] ].
		(client := ZnClient new)
			url: server localUrl; addPath: 'one';
			post.
		self assert: client isSuccess.
		self assert: client contents equals: 'OK!'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testRedirectWithCustomHeader [
	self withServerDo: [ :server | | client |
		server onRequestRespond: [ :request |
			(request headers at: 'X-Custom' ifAbsent: [ nil ]) = 'The Secret'
				ifFalse: [ ZnResponse badRequest: request ]
				ifTrue: [
					request uri firstPathSegment = 'one'
						ifTrue: [ ZnResponse redirect: 'two' ]
						ifFalse: [
							request uri firstPathSegment = 'two'
								ifTrue: [ ZnResponse ok: (ZnEntity text: 'OK!') ]
		 						ifFalse: [ ZnResponse badRequest: request ] ] ] ].
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'one';
			headerAt: 'X-Custom' put: 'The Secret';
			get.
		self assert: client isSuccess.
		self assert: client contents equals: 'OK!'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testRelativeRedirect [
	self withServerDo: [ :server | | client |
		server onRequestRespond: [ :request |
			request uri firstPathSegment = 'one'
				ifTrue: [ ZnResponse redirect: 'two' ]
				ifFalse: [
					request uri firstPathSegment = 'two'
						ifTrue: [ ZnResponse ok: (ZnEntity text: 'OK!') ]
		 				ifFalse: [ ZnResponse notFound: request uri ] ] ].
		(client := ZnClient new)
			url: server localUrl; addPath: 'one';
			post.
		self assert: client isSuccess.
		self assert: client contents equals: 'OK!'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testRelativeRedirect307 [
	self withServerDo: [ :server | | client |
		server onRequestRespond: [ :request |
			request uri firstPathSegment = 'one'
				ifTrue: [ (ZnResponse redirect: 'two') statusLine: (ZnStatusLine code: 307); yourself ]
				ifFalse: [
					((request uri firstPathSegment = 'two')
							and: [ request method = #POST and: [ request contents = 'BODY' ] ])
						ifTrue: [ ZnResponse ok: (ZnEntity text: 'OK!') ]
		 				ifFalse: [ ZnResponse notFound: request uri ] ] ].
		(client := ZnClient new)
			url: server localUrl; addPath: 'one';
			entity: (ZnEntity text: 'BODY');
			post.
		self assert: client isSuccess.
		self assert: client contents equals: 'OK!'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testRelativeRedirectUp [
	self withServerDo: [ :server | | client |
		server onRequestRespond: [ :request |
			request uri pathSegments asArray = #('a' 'b' 'c.txt')
				ifTrue: [ ZnResponse redirect: '../d.txt' ]
				ifFalse: [
					request uri pathSegments asArray = #('a' 'd.txt')
						ifTrue: [ ZnResponse ok: (ZnEntity text: 'OK!') ]
		 				ifFalse: [ ZnResponse notFound: request uri ] ] ].
		(client := ZnClient new)
			url: server localUrl; addPath: #('a' 'b' 'c.txt');
			post.
		self assert: client isSuccess.
		self assert: client contents equals: 'OK!'.
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testSpecialPosts [
	self withServerDo: [ :server |
		{ ZnEntity with: 'A'. ZnEntity with: #[ 42 ]. ZnEntity with: ''. ZnEntity with: #[ ] }
			do: [ :each |
				| client |
				(client := ZnClient new)
					url: server localUrl;
					addPath: #echo;
					entity: each;
					post.
				self assert: client isSuccess.
				self assert: (each isEmpty or: [client contents includesSubstring: each printString ]).
				client close.
				(client := ZnClient new)
					beOneShot;
					url: server localUrl;
					addPath: #echo;
					entity: each;
					post.
				self assert: client isSuccess.
				self assert: (each isEmpty or: [client contents includesSubstring: each printString ]) ] ]
]

{ #category : 'tests' }
ZnClientTest >> testTimeout [
	self withServerDo: [ :server |
		self
			should: [
				ZnClient new
					timeout: 1;
					url: server localUrl;
					addPath: 'echo';
					queryAt: 'delay' put: '2';
					get ]
			raise: ConnectionTimedOut ]
]

{ #category : 'tests' }
ZnClientTest >> testUploadSmallDocument [
	self withServerDo: [ :server | | client contents path |
		path := ZnFileSystemUtils fullNameFor: 'small.txt'.
		contents := String streamContents: [ :stream |
			stream print: DateAndTime now; space; print: 9999 atRandom ].
		ZnFileSystemUtils deleteIfExists: 'small.txt'.
		ZnFileSystemUtils writeStreamFor: path do: [ :stream | stream nextPutAll: contents ].
		(client := ZnClient new)
			url: server localUrl;
			addPath: 'echo';
			uploadEntityFrom: path.
		self assert: client request entity contentType equals: ZnMimeType textPlain.
		client contentType: ZnMimeType textPlain. "Not needed, just test the code path"
		self assert: client request entity contentType equals: ZnMimeType textPlain.
		client post.
		self assert: client isSuccess.
		self assert: client entity contentType equals: ZnMimeType textPlain.
		self assert: (client contents includesSubstring: contents).
		client close.
		ZnFileSystemUtils deleteIfExists: 'small.txt' ]
]

{ #category : 'tests' }
ZnClientTest >> testUsernamePassword [
	self withServerDo: [ :server | | client |
		server authenticator: (ZnBasicAuthenticator username: 'foo' password: 'secret').
		(client := ZnClient new)
			url: server localUrl;
			addPathSegment: 'echo';
			get.
		self deny: client isSuccess.
		self assert: client response isAuthenticationRequired.
		client
			username: 'foo' password: 'secret';
			get.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'Zinc').
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testUsernamePasswordInUserInfo [
	self withServerDo: [ :server | | url client |
		server authenticator: (ZnBasicAuthenticator username: 'foo' password: 'secret').
		url := server localUrl.
		url username: 'foo'; password: 'secret'; addPathSegment: 'echo'.
		(client := ZnClient new)
			get: url.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'Zinc').
		client close ]
]

{ #category : 'tests' }
ZnClientTest >> testUsernamePasswordTwice [
	self withServerDo: [ :server | | client |
		server authenticator: (ZnBasicAuthenticator username: 'foo' password: 'secret').
		(client := ZnClient new)
			url: server localUrl;
			addPathSegment: 'echo';
			username: 'foo' password: 'secret';
			get.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'Zinc').
		client get.
		self assert: client isSuccess.
		self assert: (client contents includesSubstring: 'Zinc').
		client close ]
]

{ #category : 'private' }
ZnClientTest >> withServerDo: block [
	ZnServer withOSAssignedPortDo: block
]
