//> using target.platform jvm native
package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}

import java.util.concurrent.atomic.{AtomicIntegerArray, AtomicLongArray, AtomicReferenceArray}

// The Java classes; Scala.js has none of them, see `AtomicArrayBackendJs.scala`.
private[atomic] type JIntArray = AtomicIntegerArray
private[atomic] type JLongArray = AtomicLongArray
private[atomic] type JRefArray[E] = AtomicReferenceArray[E]
