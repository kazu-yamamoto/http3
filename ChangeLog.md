# Revision history for http3

## 0.2.2

The server now refuses CONNECT with `:scheme` or `:path`, which the client
of 0.2.1 or earlier sends.

* Refuse malformed messages
  [#129](https://github.com/kazu-yamamoto/http3/pull/129)
* Keep the QPACK encoder's table small and in step
  [#130](https://github.com/kazu-yamamoto/http3/pull/130)
* Keep an HQ connection alive while a request is served
  [#131](https://github.com/kazu-yamamoto/http3/pull/131)

## 0.2.1

* Need network 4.0 on Windows
  [#126](https://github.com/kazu-yamamoto/http3/pull/126)
* Need network 4.0.1 on Windows
  [#128](https://github.com/kazu-yamamoto/http3/pull/128)

## 0.2.0

A major release: it requires quic 0.4 and http-semantics 0.5, and the
constructors of the configuration records are hidden.  The library's
threads are now told to stop and return by themselves, and a client can
give up on a request or the connection (the clients' `runWith`).  The
server's `runWith` and `runIOWith` are now `runGracefully` and
`runIOGracefully`, and HQ's server has `runGracefully` too.  In
`runIO`, `sioReadRequest` throws an `HTTPError` once the connection is
over, and the application's threads are given a second before they are
killed.

* Export the exception types from Client and Server
  [#70](https://github.com/kazu-yamamoto/http3/pull/70)
* Hide the constructors of the configuration records
  [#71](https://github.com/kazu-yamamoto/http3/pull/71)
* Refuse a push after outBodyPushFinal or outBodyCancel
  [#72](https://github.com/kazu-yamamoto/http3/pull/72)
* Follow quic 0.4 and network-control 0.2, whose integers are Int64
  [#73](https://github.com/kazu-yamamoto/http3/pull/73)
* Let the library's threads return when the context is done
  [#74](https://github.com/kazu-yamamoto/http3/pull/74)
* Let runIO's request threads give up on HEADERS when the context is done
  [#75](https://github.com/kazu-yamamoto/http3/pull/75)
* Give up on a blocked QPACK section when the context stops or the connection ends
  [#76](https://github.com/kazu-yamamoto/http3/pull/76)
* Reset a runIO response whose sending fails
  [#77](https://github.com/kazu-yamamoto/http3/pull/77)
* Stop the library's threads with time-manager's stopAfterWithGrace
  [#78](https://github.com/kazu-yamamoto/http3/pull/78)
* Let a client give up on a request or the connection
  [#79](https://github.com/kazu-yamamoto/http3/pull/79)
* Let a server handler send informational (1xx) responses
  [#80](https://github.com/kazu-yamamoto/http3/pull/80)
* Follow http-semantics 0.5: its errors, and giving up with a result
  [#81](https://github.com/kazu-yamamoto/http3/pull/81)
* Drop the timers per stream, and keep a connection alive for an application
  [#82](https://github.com/kazu-yamamoto/http3/pull/82)
* Use WinIO on Windows for what opens sockets, as network 4 needs
  [#83](https://github.com/kazu-yamamoto/http3/pull/83)
* Build qif-enc and qif-dec again: a stream ID is an Int64
  [#84](https://github.com/kazu-yamamoto/http3/pull/84)
* Use WinIO on Windows only with a GHC network 4 supports
  [#85](https://github.com/kazu-yamamoto/http3/pull/85)
* Throw RequestIsUnprocessed for a request the server's GOAWAY leaves unprocessed
  [#86](https://github.com/kazu-yamamoto/http3/pull/86)
* Print the handler's own failure, not what the peer caused
  [#87](https://github.com/kazu-yamamoto/http3/pull/87)
* Do not take the end of our own reset for the end of the response
  [#88](https://github.com/kazu-yamamoto/http3/pull/88)
* Reset with the stream's own HTTP/3 code, translate QPACK failures in the client, and quiet the HQ server
  [#89](https://github.com/kazu-yamamoto/http3/pull/89)
* test: let the client of a RunIO test go with the test
  [#90](https://github.com/kazu-yamamoto/http3/pull/90)
* Give up a blocked field section with its request, and bring the HQ client in line
  [#91](https://github.com/kazu-yamamoto/http3/pull/91)
* Run the client and the runIO threads under thread managers, not async, and give up library writes and waits once stopping
  [#92](https://github.com/kazu-yamamoto/http3/pull/92)
* Close a normal end with H3_NO_ERROR
  [#93](https://github.com/kazu-yamamoto/http3/pull/93)
* Give up setting a connection up, and sending, as told
  [#94](https://github.com/kazu-yamamoto/http3/pull/94)
* Follow quic's closeStreamWith, recvStreamWith and acceptStreamWith
  [#95](https://github.com/kazu-yamamoto/http3/pull/95)
* Return from a server's run when the peer closes normally
  [#96](https://github.com/kazu-yamamoto/http3/pull/96)
* Test that a given-up request stops its body's sender
  [#97](https://github.com/kazu-yamamoto/http3/pull/97)
* Allow tls 2.7, and make the trailers' hash strict
  [#98](https://github.com/kazu-yamamoto/http3/pull/98)
* Require http-semantics 0.5
  [#99](https://github.com/kazu-yamamoto/http3/pull/99)
* Pin quic bc35678c and tls to hs-tls 0539aab7
  [#100](https://github.com/kazu-yamamoto/http3/pull/100)
* Pin quic 9025fbdd and hs-tls 4e0e6f9c
  [#101](https://github.com/kazu-yamamoto/http3/pull/101)
* Queue decoder instructions for a writer thread
  [#102](https://github.com/kazu-yamamoto/http3/pull/102)
* Let the reader tell a normal close met while going away
  [#103](https://github.com/kazu-yamamoto/http3/pull/103)
* Pin quic 9d553178 and hs-tls 3c317089
  [#104](https://github.com/kazu-yamamoto/http3/pull/104)
* Pin quic to 454d1971
  [#105](https://github.com/kazu-yamamoto/http3/pull/105)
* util: stop the client and the server cleanly
  [#106](https://github.com/kazu-yamamoto/http3/pull/106)
* Add runGracefully and runIOGracefully
  [#107](https://github.com/kazu-yamamoto/http3/pull/107)
* HQ: add runGivingUp and runGracefully
  [#108](https://github.com/kazu-yamamoto/http3/pull/108)
* Pin quic ac54ed5d, and drain h3-server with scShutdownGrace
  [#109](https://github.com/kazu-yamamoto/http3/pull/109)
* Pin quic f9e27a52 and hs-tls 9be7dee2, and document the drain's bound
  [#110](https://github.com/kazu-yamamoto/http3/pull/110)
* Require quic 0.4
  [#111](https://github.com/kazu-yamamoto/http3/pull/111)
* Rename newSourceWith to newSourceReading
  [#112](https://github.com/kazu-yamamoto/http3/pull/112)
* Rename runGivingUp to runWith, remove the deprecated server runWith, and align util with quic
  [#113](https://github.com/kazu-yamamoto/http3/pull/113)
* Stop a request's sender once done, and fork the decoder stream writer with the context
  [#114](https://github.com/kazu-yamamoto/http3/pull/114)
* Follow time-manager renames and rename newQDecoderWith to newQDecoderStoppable
  [#115](https://github.com/kazu-yamamoto/http3/pull/115)
* util: print Gave up as the other clients do, and report I/O errors in one line
  [#116](https://github.com/kazu-yamamoto/http3/pull/116)
* Address the minor items of audit 4
  [#117](https://github.com/kazu-yamamoto/http3/pull/117)
* runIO: throw from sioReadRequest once the connection is over
  [#118](https://github.com/kazu-yamamoto/http3/pull/118)
* Keep the QPACK encoder stream whole, give up requests on client stop, and exit 1 on a second Ctrl-C on Windows
  [#119](https://github.com/kazu-yamamoto/http3/pull/119)
* Take the STM action last in newQDecoderStoppable and newQDecoderStoppableBySection
  [#120](https://github.com/kazu-yamamoto/http3/pull/120)
* Say that both QPACK stream writers are forked in withContext'
  [#121](https://github.com/kazu-yamamoto/http3/pull/121)
* Drop async from h3-client
  [#122](https://github.com/kazu-yamamoto/http3/pull/122)
* Take quic, http2, tls and time-manager from Hackage
  [#123](https://github.com/kazu-yamamoto/http3/pull/123)

## 0.1.12

The client now throws a stream error it detects as `StreamResetIsSent`,
not as a connection error.  New exceptions: `StreamResetIsSent`,
`UnsupportedRequest` and `InvalidContentLength`.

* Release the stream of a request refused with 431 in runIO
  [#58](https://github.com/kazu-yamamoto/http3/pull/58)
* Reset the stream on outBodyCancel
  [#59](https://github.com/kazu-yamamoto/http3/pull/59)
* HQ: do not end a body on a step that fills nothing
  [#61](https://github.com/kazu-yamamoto/http3/pull/61)
* HQ: stop the handlers once the connection is gone
  [#62](https://github.com/kazu-yamamoto/http3/pull/62)
* Client: throw a stream error as one, and at once
  [#63](https://github.com/kazu-yamamoto/http3/pull/63)
* Client: act on the server's GOAWAY
  [#64](https://github.com/kazu-yamamoto/http3/pull/64)
* runIO: send a Stream Cancellation for a request not read to the end
  [#65](https://github.com/kazu-yamamoto/http3/pull/65)
* QPACK: send encoder instructions outside the encoder's lock
  [#66](https://github.com/kazu-yamamoto/http3/pull/66)
* HQ: support OutBodyStreamingIface and refuse non-GET requests
  [#67](https://github.com/kazu-yamamoto/http3/pull/67)
* Server: send nothing on a stream after closing the connection for it
  [#68](https://github.com/kazu-yamamoto/http3/pull/68)
* Fix low-priority review findings
  [#69](https://github.com/kazu-yamamoto/http3/pull/69)

## 0.1.11

* Do not take a closed connection for a QPACK stream error
  [#57](https://github.com/kazu-yamamoto/http3/pull/57)

## 0.1.10

These changes were made on main without PRs.

* New `runWith` and `runIOWith`: the connection goes away with two
  GOAWAYs and ends once the requests taken are answered.
* `runIO` processes each request stream in a thread of its own and
  returns once `sioDone` is called and every request is answered.
* Request streams are closed with H3_NO_ERROR (server) and
  H3_REQUEST_CANCELLED (client).
* A request that the server never started is rejected with
  H3_REQUEST_REJECTED, and the client gets the reset code as
  `StreamResetIsReceived`.
* A connection error stops where it is sent.
* Validate PUSH_PROMISE, CANCEL_PUSH, GOAWAY and MAX_PUSH_ID, and skip
  unknown frames.
* Answer 431 to a HEADERS frame longer than the limit, and check what
  follows the trailers.
* QPACK: validate the prefix, references and Insert Count Increment, and
  make a badly encoded field section QPACK_DECOMPRESSION_FAILED.
* HQ server: reset unfinished responses, and parse and bound the request
  line.
* Requires `quic` 0.3.20. The library's dependencies are bounded.

## 0.1.9

* A connection's threads are waited for, up to five seconds, before `run`
  returns and quic tears the connection down.
  [#55](https://github.com/kazu-yamamoto/http3/pull/55)
* Requires `time-manager` 0.5, `http2` 5.4.10 and `quic` 0.3.18.

## 0.1.8

* Allow time-manager 0.4.
* Keep the encoder's dynamic table in step when Huffman makes a field longer.
  [#43](https://github.com/kazu-yamamoto/http3/pull/43)
* Decode an encoder instruction once it has all arrived.
  [#44](https://github.com/kazu-yamamoto/http3/pull/44)
* Do not take a body cut short for a whole one.
  [#45](https://github.com/kazu-yamamoto/http3/pull/45)
* Reset a client request cut short instead of ending it.
  [#46](https://github.com/kazu-yamamoto/http3/pull/46)
* Take the final response past informational ones.
  [#47](https://github.com/kazu-yamamoto/http3/pull/47)
* Accept a content-length on a response with no content.
  [#48](https://github.com/kazu-yamamoto/http3/pull/48)
* Reset the stream of a failed handler with H3_INTERNAL_ERROR.
  [#49](https://github.com/kazu-yamamoto/http3/pull/49)
* Evict from the decoder's table by size, and refuse an entry too large.
  [#50](https://github.com/kazu-yamamoto/http3/pull/50)
* Tests: keep the cases that need /drain out of h3ErrorSpec.
  [#42](https://github.com/kazu-yamamoto/http3/pull/42)

## 0.1.7

* Require quic 0.3.10.
  [#41](https://github.com/kazu-yamamoto/http3/pull/41)
* Close the connection with H3_CLOSED_CRITICAL_STREAM when one of our
  QPACK streams is closed.
  [#40](https://github.com/kazu-yamamoto/http3/pull/40)
* QPACK: send Set Dynamic Table Capacity only when the capacity changes.
  `getMaxTableCapacity` is new.
  [#40](https://github.com/kazu-yamamoto/http3/pull/40)
* h3-server: allow more unidirectional streams.
  [#39](https://github.com/kazu-yamamoto/http3/pull/39)
* Tests: `h3ErrorSpec` can run against a server elsewhere.
  [#38](https://github.com/kazu-yamamoto/http3/pull/38)

## 0.1.6

* Require quic 0.3.9 and http2 5.4.6.
  [#21](https://github.com/kazu-yamamoto/http3/pull/21)
  [#30](https://github.com/kazu-yamamoto/http3/pull/30)
  [#37](https://github.com/kazu-yamamoto/http3/pull/37)
* QPACK: fix the dynamic table where the two ends disagreed.
  [#21](https://github.com/kazu-yamamoto/http3/pull/21)
* QPACK: stop counting a blocked stream however its wait ends.
  [#23](https://github.com/kazu-yamamoto/http3/pull/23)
* QPACK: evict an unreferenced entry once its insertion is acknowledged.
  [#24](https://github.com/kazu-yamamoto/http3/pull/24)
* QPACK: send and act on Stream Cancellation.
  [#26](https://github.com/kazu-yamamoto/http3/pull/26)
  [#35](https://github.com/kazu-yamamoto/http3/pull/35)
* QPACK: insert with a reference to a name not yet acknowledged.
  [#32](https://github.com/kazu-yamamoto/http3/pull/32)
* Hold a field section to our SETTINGS_MAX_FIELD_SECTION_SIZE while
  decoding.  `FieldSectionTooLarge` is new.
  [#28](https://github.com/kazu-yamamoto/http3/pull/28)
* Keep to the peer's SETTINGS_MAX_FIELD_SECTION_SIZE when sending.
  `FieldSectionTooLargeForPeer` is new.
  [#33](https://github.com/kazu-yamamoto/http3/pull/33)
* Read on past an empty DATA frame.
  [#22](https://github.com/kazu-yamamoto/http3/pull/22)
* Treat a message with a connection-specific field as malformed.
  `ConnectionSpecificField` is new.
  [#29](https://github.com/kazu-yamamoto/http3/pull/29)
* Refuse a second control or QPACK stream, and a push stream.
  [#25](https://github.com/kazu-yamamoto/http3/pull/25)
* Stop reading a unidirectional stream of an unknown type, and refuse a
  server-initiated bidirectional stream.
  [#31](https://github.com/kazu-yamamoto/http3/pull/31)
* Client: do not reset a stream the server stops with STOP_SENDING.
  [#36](https://github.com/kazu-yamamoto/http3/pull/36)
* Close a unidirectional stream we stop reading.
  [#37](https://github.com/kazu-yamamoto/http3/pull/37)
* `TableOperation` in `Network.QPACK` has a new field, `getHeaderSize`.
  [#33](https://github.com/kazu-yamamoto/http3/pull/33)

## 0.1.5

* Security fixes.  Require http2 5.4.5.
* Refuse a QPACK index that names nothing.
  [#12](https://github.com/kazu-yamamoto/http3/pull/12)
  [#20](https://github.com/kazu-yamamoto/http3/pull/20)
* Limit the frame payload we hold.
  [#13](https://github.com/kazu-yamamoto/http3/pull/13)
* Size the Huffman scratch buffer to what it has to hold.
  [#14](https://github.com/kazu-yamamoto/http3/pull/14)
* Read a unidirectional stream type as a variable-length integer.
  [#16](https://github.com/kazu-yamamoto/http3/pull/16)
* Do not hand the application a request already rejected.
  [#17](https://github.com/kazu-yamamoto/http3/pull/17)
* Check a message against its content-length.
  [#18](https://github.com/kazu-yamamoto/http3/pull/18)
* Read the whole SETTINGS frame and refuse a repeated or truncated one.
  [#19](https://github.com/kazu-yamamoto/http3/pull/19)
  [#20](https://github.com/kazu-yamamoto/http3/pull/20)
* Give the application the peer's address, not our own.
  [#10](https://github.com/kazu-yamamoto/http3/pull/10)
* `Network.HTTP3.Internal` and `Network.QPACK.Internal` changed.

## 0.1.4

* adding ecUseHuffman to defaultQEncoderConfig

## 0.1.3

* Using quic v0.3.

## 0.1.2

* Updating dependencies.

## 0.1.1

* Removing a debug logging to stdout.

## 0.1.0

* QPACK encoder now supports the dynamic table.
* Breaking change: `Config` takes 'confQEncoderConfig' and
  `confQDecoderConfig`.

## 0.0.24

* Supporting SSLKEYLOGFILE in h3-server and h3-client.
* Sending SectionAcknowledgement only when reqInsCnt /= 0.

## 0.0.23

* Enclosing IPv6 address in :authority

## 0.0.22

* Using `ThreadManager` of `time-manager`.

## 0.0.21

* Using `withHandle` of `time-manager`.

## 0.0.20

* Unregistering handle to remove ThreadId to prevent temporary
  thread leak.

## 0.0.19

* Labeling threads.
* Removing `unliftio`.
* Using `http-semantics` v0.3.

## 0.0.18

* Using http-semantics v0.2.1

## 0.0.17

* Providing ServerIO API

## 0.0.16

* Using quic v0.2

## 0.0.15

* Using http-semantics v0.2

## 0.0.14

* Preparing for tls v2.1

## 0.0.13

* Using OutBodyIface.
  [#5](https://github.com/kazu-yamamoto/http3/pull/5)

## 0.0.12

* Catching up http-semantics v0.0.1.

## 0.0.11

* Using http-semantics.

## 0.0.10

* Locking QPCK encoder
* Renaming util/{client,server} to util/{h3-client,h3-server}.

## 0.0.9

* Fixing the support for http2 v5.1.

## 0.0.8

* Using http2 v5.1.

## 0.0.7

* Supporting http2 v5.0.

## 0.0.6

* Rescuing GHC 9.0 for testing.

## 0.0.5

* Supporting http2 v4.2.0.

## 0.0.4

* Using "crypton" intead of "cryptonite".

## 0.0.3

* Fixes for HTTP/3 CONNECT proxy
  [#4](https://github.com/kazu-yamamoto/http3/pull/4)

## 0.0.2

* Catching up http2 v4.1.

## 0.0.1

* Supporting QUICv2.

## 0.0.0

* First version. Released on an unsuspecting world.
