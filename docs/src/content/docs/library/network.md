---
title: Network
description: Connections over TCP to other programs, on this computer or another one.
---

`jez.net` sends and receives bytes over TCP. A `Listener` waits for connections, and a `Connection` is one of them. [HTTP](/jez/library/http/) builds on it.

```jez
import jez.net.*

fn answer(connection: Connection): Unit = {
  mt goesOn = true
  while (goesOn) connection.readBytes() match {
    case Ok(Some(bytes)) => goesOn = connection.writeBytes(bytes).isOk
    case _               => goesOn = false
  }
}

fn main(): Result[Unit, Error] = {
  vl listener = Listener.open(0)?
  vl server = Future { listener.serve(answer) }

  vl connection = Connection.open("localhost", listener.address.port)?
  connection.write("Hello")?
  print(connection.readBytes()?.map(b => b.toText))
  Ok(())
}
```

```text title="Output"
Some(Ok(Hello))
```

## Connections

| | |
| --- | --- |
| `Connection.open(host, port, timeout = 30.seconds)` | Connects. If a name has several addresses, it tries one after another |
| `c.readBytes(most = 65536)` | Waits until something arrives, and gives back what is there. `None` if the other side has finished |
| `c.write(text)`, `c.writeBytes(bytes)` | Sends all of it |
| `c.finish()` | Says that nothing more comes from here. The other side can still send |
| `c.close()` | Ends all calls that wait for the connection |
| `c.within(5.seconds)` | The same connection with another time limit |
| `c.local`, `c.remote` | The `Address` of both ends, with `host` and `port` |

TCP only knows bytes, not messages. What one call sends can arrive in several parts, and one part can have the bytes of several calls. A part can also end in the middle of a character.

A connection closes itself when nothing refers to it any more. So `close` is only needed to end it earlier.

## Listeners

`Listener.open(port, host = "127.0.0.1", timeout = 30.seconds)` only takes connections from this computer. `host = "0.0.0.0"` takes them from everywhere, and `"::"` also those of IPv6. For port 0, the system chooses a free one, which is in `listener.address`.

`listener.serve(work)` does the work for each connection in a `Future` of its own, until something calls `listener.close()`. What has not ended by then is cancelled. The function can only use what several `Future`s can: data that never changes, and `Shared`.

`listener.accept()` waits for only one connection. If the program or the system has too many open files, both wait until there is room again.

## TLS

With TLS, nobody in between can read or change what a connection sends, and a client knows who the other side is.

| | |
| --- | --- |
| `Connection.openSecure(host, port, timeout = 30.seconds, trust = None)` | Connects, and goes on with TLS |
| `c.secure(host, trust = None)` | Goes on with TLS on an open connection, as a client. Some protocols start without it |
| `c.secureAs(certificate)` | The same as a server |
| `Certificate.read(certificates, key)` | Reads two PEM files: the certificate of a server, followed by those between it and one that clients know, and its key without a password |
| `Trust.read(certificates)` | Reads a PEM file with more certificates that a client trusts |

A client only accepts a certificate that is for `host`, not too old, and signed by someone it trusts. Otherwise, the problem is `Untrusted`:

```text
can't connect to localhost:8443: the certificate can't be trusted: certificate has expired
```

- **OpenSSL 3 has to be installed,** but only for programs that use TLS. On Linux it almost always is. On a Mac, `brew install openssl@3` installs it. Without it, the error says so.
- **The system's certificates** are those of the installed OpenSSL. On a Mac, that isn't the keychain. The variables `SSL_CERT_FILE` and `SSL_CERT_DIR` name others.
- **Versions:** TLS 1.3 and 1.2.
- **An end without a word:** with TLS, each side says when it has finished. If the connection ends without that, `readBytes` gives an error instead of `None`, because someone could have cut off the rest.

## Errors and time limits

All of them give a `Result` with a `NetError`. Its `problem` is one of these, and its `message` says more:

| Problem | When |
| --- | --- |
| `UnknownHost` | The name has no address |
| `Refused` | Nothing listens there |
| `TimedOut` | The time was up |
| `Closed` | Either side has closed the connection |
| `InUse` | Another program listens at this port |
| `Untrusted` | The certificate of the other side is wrong |
| `Other` | Everything else |

```jez
import jez.net.*

fn main(): Unit =
  Connection.open("no-such-host.invalid", 80) match {
    case Ok(_)  => print("connected")
    case Err(e) => print("${e.problem}: ${e.message}")
  }
```

```text title="Output"
UnknownHost: can't connect to no-such-host.invalid:80: there is no such host
```

The `timeout` of a connection is for each call: for all of `open`, for all that `secure` and `secureAs` do, and for each part that `readBytes` waits for or that a `write` can't send yet. Someone who reads slowly but steadily doesn't end a long `write`.

## With Futures

A `Future` that waits for the network needs no processor core, so thousands can wait at the same time. Cancelling it ends the wait at once. Only the search for the address of a name goes on without it.

Several `Future`s can use one connection, for example one that reads and one that writes. If two write at the same time, their bytes can get mixed.

Nothing can wait for the network inside `use` of a `Shared`, because the others need the data in the meantime.

## All functions

The API has everything about [`jez.net`](/jez/api/jez.net/).
