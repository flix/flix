/*
 * Copyright 2018 Simon Meldahl Schmidt
 * Copyright 2018-2021 Jonathan Lindegaard Starup
 * Copyright 2021 Justin Fargnoli
 * Copyright 2022 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Functions for message passing over channels.
///
pub mod Channel {

    use Time.TimeUnit

    import java.lang.{Thread => JThread}

    ///
    /// Returns a new buffered channel with capacity for `n` elements.
    ///
    pub def buffered(n: Int32): (Sender[t], Receiver[t]) \ Chan =
        let m = if (n < 0) 0 else n;
        %%CHANNEL_NEW%%(m)

    ///
    /// Returns a new unbuffered channel (i.e. a channel with zero capacity).
    ///
    pub def unbuffered(): (Sender[t], Receiver[t]) \ Chan = buffered(0)

    ///
    /// Receives a message from the given channel `r`.
    ///
    /// Blocks until a message is dequeued.
    ///
    pub def recv(receiver: Receiver[t]): t \ { Chan, NonDet } = %%CHANNEL_GET%%(receiver)

    ///
    /// Sends the message `m` on the given channel `s`.
    ///
    /// Blocks until the message is enqueued.
    ///
    pub def send(m: t, sender: Sender[t]): Unit \ Chan = %%CHANNEL_PUT%%(sender, m)

    ///
    /// Returns a channel that receives the `Unit` message after `duration` in the given time `unit`.
    ///
    pub def timeout(duration: Int32, unit: TimeUnit): Receiver[Unit] \ { Chan, IO } =
        let millis = Int32.toInt64(duration * TimeUnit.toMilliseconds(unit));
        let (tx, rx) = Channel.buffered(1);
        spawn { JThread.sleep(millis); send((), tx) } @ Global;
        rx

    ///
    /// Functions for multiple-producer, multiple-consumer channels.
    ///
    mod Mpmc {

        import dev.flix.runtime.Host
        import java.util.concurrent.CyclicBarrier
        import java.util.concurrent.locks.Condition
        import java.util.concurrent.locks.{ReentrantLock => JReentrantLock}

        ///
        /// Type of multiple-producer, multiple-consumer (mpmc) channels.
        ///
        /// The tuple corresponds to (
        ///   `admin` - The administration info of the channel.
        ///   `elementDeque` - a deque of the channel elements but only used as a
        ///       queue.
        /// )
        ///
        /// The region type parameter is here to avoid losing type constraints in
        /// Monomorpher/Lowering. `Mpmc[t, Global]` should always be used.
        ///
        /// -- Conditions and Signalling --
        /// When a channel needs to notify threads about available space or elements
        /// then every relevant thread is signalled. This means the if multiple
        /// threads are waiting to retrieve an element and an element arrives they
        /// all get woken up and most of them will again wait on a new element.
        ///
        /// -- Difference of `waitingGetters` and `waitingPutters` --
        /// The reason for the difference between `waitingGetters` and
        /// `waitingPutters` is the select expression. A thread can only wait for
        /// one condition which is a problem when a select expression requires
        /// waiting for a set of channels. Therefore the thread makes a condition
        /// that represents the select expression and hands that to every channel
        /// involved. put is not supported in select so a single condition can be
        /// reused for all insertions.
        ///
        /// -- Locks --
        /// Every condition is tied to a lock but a lock can exist on its own. The
        /// channel has a lock that needs to be held to operate on
        /// `elementDeque`, `size`, `waitingGetters` and `waitingPutters`. The
        /// `waitingPutters` condition is tied to the channel lock while the
        /// conditions in `waitingPutters` comes from locks created by the get
        /// function or the select function.
        ///
        /// -- Difference between buffered and unbuffered channels --
        ///
        /// An unbuffered channel works *almost* like a buffered channel with a
        /// buffer size of 1. The difference is in the behaviour of the thread
        /// executing `put`.
        ///
        /// For a buffered channel, `put` blocks until space is available. Once it
        /// is, the value is added to the channel and `put` returns.
        ///
        /// For an unbuffered channel, the thread executing `put` needs to perform
        /// a [synchronous rendezvous](https://en.wikipedia.org/wiki/Barrier_(computer_science))
        /// with the thread executing `get`.
        ///
        /// -- Mpmc / MpmcAdmin split --
        /// The select function must work on heterogeneous channel collections,
        /// which cannot happen without existential types. This means that the
        /// non-polymorphic aspects relevant to select is split into its own
        /// structure on which select can operate.
        ///
        enum Mpmc[a: Type, _r: Region](
            MpmcAdmin, // admin
            MutDeque[a, Global] // elementDeque
        )

        /// Returns the `MpmcAdmin` of `c`.
        @LoweringTargetChannel
        pub def mpmcAdmin(c: Mpmc[a, Global]): MpmcAdmin = {
            let Mpmc.Mpmc(admin, _) = c;
            admin
        }

        ///
        /// MpmcAdmin holds administrative information on the channel.
        ///
        /// The tuple corresponds to (
        ///   `id` - an unique id used to order the locking of sets of channels.
        ///       This avoids deadlocks.
        ///   `channelLock` - the lock that guards usage of `elementDeque`,
        ///       `waitingGetters` and `waitingPutters`.
        ///   `unBuffered` - If the channel is unbuffered then an insertion must
        ///       wait for a retrieval before continuing. A channel with a buffer
        ///       size of zero means that `unBuffered` is true and `maxSize`
        ///       is one. In every other case `unBuffered` is false and
        ///       `maxSize` corresponds to the buffer size.
        ///   `size` - the current number of elements in the channel. This is
        ///       here to support select on the non-polymorphic admin values.
        ///   `maxSize` - the maximum number of elements allowed in
        ///       `elementDeque`. This is strictly positive.
        ///   `waitingGetters` - a set of conditions that are waiting for an
        ///       element. This set is notified and cleared after each new element.
        ///       An available element is not guaranteed when notified.
        ///   `rendezvous` - a cyclic barrier used to implement synchronous
        ///       rendezvous between putter and getter (only used for unbuffered
        ///       channels).
        ///   `waitingPutters` - a condition that is waiting for an element.
        ///       The condition is notified after each new element. Available space
        ///       is not guaranteed when notified.
        /// )
        enum MpmcAdmin(
            Int64, // id
            ReentrantLock, // channelLock
            Bool, // unBuffered
            Int32, // maxSize
            Ref[Int32, Global], // size
            MutList[(ReentrantLock, Condition), Global], // waitingGetters
            CyclicBarrier, // rendezvous
            Condition // waitingPutters
        )

        ///
        /// Type of reentrant mutual exclusion locks.
        ///
        enum ReentrantLock(JReentrantLock)

        ///
        /// Creates a new channel. A runtime error occurs if `bufferSize` is
        /// negative. A channel with `bufferSize` zero means that sending and
        /// receiving is syncronized.
        ///
        @LoweringTargetChannel
        pub def newChannel(bufferSize: Int32): Mpmc[a, Global] \ IO = unsafe Write[Global] as IO {
            if (bufferSize < 0)
                bug!("bufferSize < 0")
            else {
                let unBuffered = bufferSize == 0;
                let reentrantLock = newLock(fairness());
                let size = Ref.fresh(Global, 0);
                Mpmc.Mpmc(
                    MpmcAdmin.MpmcAdmin(
                        Host.newId(),
                        reentrantLock,
                        unBuffered,
                        if (unBuffered) 1 else bufferSize,
                        size,
                        MutList.empty(Global),
                        new CyclicBarrier(2),
                        newCondition(reentrantLock)
                    ),
                    MutDeque.empty(Global)
                )
            }
        }

        ///
        /// Creates a new channel tuple (sender, receiver)
        ///
        @LoweringTargetChannel
        pub def newChannelTuple(bufferSize: Int32): (Mpmc[a, Global], Mpmc[a, Global]) \ IO =
            let c = newChannel(bufferSize);
            (c, c)

        ///
        /// Sends the element `e` on the channel `c`. This is blocking if the
        /// channel is full or unbuffered.
        ///
        /// Implements the expression `c <- e`.
        ///
        @LoweringTargetChannel
        pub def put(e: a, c: Mpmc[a, Global]): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
            let Mpmc.Mpmc(admin, elementDeque) = c;
            let MpmcAdmin.MpmcAdmin(_, channelLock, unBuffered, _, size, _, rendezvous, _) = admin;
            lock(channelLock);

            // Block until the channel is not full
            awaitAvailableSpace(admin);

            // Insert the new element and update size
            MutDeque.pushBack(e, elementDeque);
            Ref.put(Ref.get(size) + 1, size);

            // Signal the waiting getters that an element has arrived
            signalGetters(admin);

            unlock(channelLock);

            // If the channel is unbuffered, wait for the element to be handed off
            // before continuing.
            if (unBuffered) { discard rendezvous.await() }
        }

        ///
        /// Retrieves an element from the channel `c`. This is blocking if the
        /// channel is empty.
        ///
        /// Implements to the expression `<- c`.
        ///
        @LoweringTargetChannel
        pub def get(c: Mpmc[a, Global]): a \ IO =
            let MpmcAdmin.MpmcAdmin(_, channelLock, _, _, _, _, _, _) = mpmcAdmin(c);
            lock(channelLock);

            // Get the next available element
            getHelper(c)
            // no need to unlock because getHelper unlocks

        ///
        /// Retrieves an element from the channel `c` and unlocks `locks` after doing so.
        /// Assumes the channel to be non-empty.
        ///
        @LoweringTargetChannel
        pub def unsafeGetAndUnlock(c: Mpmc[a, Global], locks: List[ReentrantLock]): a \ IO = unsafe { Read[Global], Write[Global] } as IO {
            let Mpmc.Mpmc(admin, elementDeque) = c;
            let MpmcAdmin.MpmcAdmin(_, channelLock, _, _, size, _, _, _) = admin;
            lock(channelLock);

            // Gets an element from the channel c which must be non-empty
            // and update the size.
            let optionalElement = MutDeque.popFront(elementDeque);

            let value = match optionalElement {
                case None =>
                    // The compiler should only use `unsafeGetAndUnlock` based on the
                    // guaranteed output of `select`, so this should never happen.
                    bug!("assertiveGet could not retrieve channel element")

                case Some(element) =>
                    // Signal waiting setters that the channel has space
                    Ref.put(Ref.get(size) - 1, size);
                    onGetComplete(admin);
                    // channelLock is now unlocked
                    element
            };

            // Unlock all the locks
            List.forEach(unlock, locks);

            value
        }

        ///
        /// Returns the index of the first channel that has an element in the array
        /// along with a set of locks to be unlocked after retrieval.
        /// Returns `(-1, _)` if no channels have elements and `blocking == false`,
        /// otherwise this blocks.
        /// OBS: In the blocking case, caller Must call `unlockLocks` on the
        ///      returned list of locks post call.
        ///      In the non-blocking case, selectFrom unlocks all locks first
        ///
        @LoweringTargetChannel
        pub def selectFrom(
            channels: List[MpmcAdmin],
            blocking: Bool
        ): (Int32, List[ReentrantLock]) \ IO =
            // Create a new lock and condition for this select. The condition is
            // potentially put into the waiting getters of the channels if a
            // default isn't defined.
            let selectLock = newLock(fairness());
            let selectCondition = newCondition(selectLock);

            // Sort locks to avoid deadlocks
            let sortedLocks = channels
                |> List.sortBy(match MpmcAdmin.MpmcAdmin(id, _, _, _, _, _, _, _) -> id)
                |> List.map(match MpmcAdmin.MpmcAdmin(_, rlock, _, _, _, _, _, _) -> rlock);
            selectHelper(channels, blocking, sortedLocks, selectLock, selectCondition)

        ///
        /// The fairness policy of the locks.
        ///
        def fairness(): Bool = false

        ///
        /// Wait for the channel to have available space.
        /// The channel lock is expected to be held.
        ///
        def awaitAvailableSpace(c: MpmcAdmin): Unit \ IO = unsafe Read[Global] as IO {
            let MpmcAdmin.MpmcAdmin(_, _, _, maxSize, size, _, _, waitingPutters) = c;
            if (Ref.get(size) == maxSize) {
                waitingPutters.await();
                awaitAvailableSpace(c)
            } else {
                ()
            }
        }

        ///
        /// Recursive helper function for get, it repeatedly attempts to retrieve an
        /// element.
        /// 1) try to retrieve element, if so, return
        /// 2) wait for a new element
        /// 3) wake up, go to 1)
        ///
        /// The channel lock is expected to be held, and will be unlocked on return.
        ///
        def getHelper(c: Mpmc[a, Global]): a \ IO = unsafe { Read[Global], Write[Global] } as IO {
            let Mpmc.Mpmc(admin, elementDeque) = c;
            let MpmcAdmin.MpmcAdmin(_, channelLock, _, _, size, waitingGetters, _, _) = admin;

            // Try to get the element (which could already be taken by someone
            // else) and update size.
            let optionalElement = MutDeque.popFront(elementDeque);

            match optionalElement {
                case None => {
                    // No element was found
                    // Create a new lock and condition
                    let conditionLock = newLock(fairness());
                    lock(conditionLock);

                    let condition = newCondition(conditionLock);
                    // Add Lock and Condition Pair to the channel
                    MutList.push((conditionLock, condition), waitingGetters);

                    // Temporarily unlock the channel while waiting. This is
                    // necessary as the condition comes from a different lock.
                    unlock(channelLock);
                    // We still hold the condition lock so there is no race here
                    condition.await();
                    lock(channelLock);

                    // Someone signalled that an element was put in the channel but
                    // it might not be actually be there when we get to it.
                    unlock(conditionLock);

                    getHelper(c)
                }

                case Some(e) =>
                    // Signal waiting setters that the channel has space
                    Ref.put(Ref.get(size) - 1, size);
                    onGetComplete(admin);
                    // channelLock is now unlocked
                    e
            }
        }

        ///
        /// Recursive helper function for select, returns the index of the first
        /// channel that has an element in the array along with a set of locks to
        /// be unlocked after retrieval. Returns `(-1, _)` and unlocks
        /// `sortedLocks` if no channels have elements and `blocking == false`,
        /// otherwise this blocks.
        ///
        def selectHelper(
            channels: List[MpmcAdmin],
            blocking: Bool,
            sortedLocks: List[ReentrantLock],
            selectLock: ReentrantLock,
            selectCondition: Condition
        ): (Int32, List[ReentrantLock]) \ IO = unsafe Read[Global] as IO {
            // Lock all locks in sorted order. This avoids the case
            // where a channel receives an element while the later channels are
            // searched for elements but before we place the condition on the
            // channels.
            List.forEach(lock, sortedLocks);

            // Lock the select lock. Channels cannot signal the select condition
            // while this lock is held.
            lock(selectLock);

            // Find the first channel with an available element (channels are
            // searched in written order).
            /* TODO: Optimization opportunity. The order of searching here could be
                     randomized to avoid starvation scenarios).
            */
            let index = channels
                |> List.mapWithIndex(
                    i -> match MpmcAdmin.MpmcAdmin(_, _, _, _, size, _, _, _) -> {
                        (Ref.get(size) > 0, i)
                    }
                )
                |> List.findLeft(match (b, _) -> b)
                |> Option.map(snd);

            match index {
                case Some(i) =>
                    (i, sortedLocks `List.append` (selectLock :: Nil))

                case None => {
                    // No channel had an element ready
                    if (blocking) {
                        // We have to wait for an element
                        // Add our condition to all channels to get notified when a
                        // new element is added.
                        List.forEach(addGetter(selectLock, selectCondition), channels);

                        // Unlock all channels in sorted order, so other threads
                        // may input elements. The order is not important for
                        // correctness.
                        List.forEach(unlock, sortedLocks);

                        // Wait for an element to be added to any of the channels
                        selectCondition.await();

                        // Unlock the selectLock
                        unlock(selectLock);

                        // Try again
                        selectHelper(channels, blocking, sortedLocks, selectLock, selectCondition)
                    } else {
                        (sortedLocks `List.append` (selectLock :: Nil))
                            |> List.forEach(unlock);
                        (-1, Nil)
                    }
                }
            }
        }

        ///
        /// Add a condition to the list of waiting getters.
        /// The channel lock is expected to be held.
        ///
        def addGetter(l: ReentrantLock, cond: Condition, c: MpmcAdmin): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
            let MpmcAdmin.MpmcAdmin(_, _, _, _, _, waitingGetters, _, _) = c;
            MutList.push((l, cond), waitingGetters)
        }

        ///
        /// Signals and clears the waiting getters.
        /// The channel lock is expected to be held.
        ///
        def signalGetters(c: MpmcAdmin): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
            let MpmcAdmin.MpmcAdmin(_, _, _, _, _, waitingGetters, _, _) = c;

            // Signal waitingGetters that there is an element available
            let signalLockConditionPair = match (conditionLock, condition) -> {
                lock(conditionLock);
                condition.signalAll();
                unlock(conditionLock)
            };

            MutList.forEach(signalLockConditionPair, waitingGetters);

            // Clear waitingGetters. If a waitingGetter does not receive an
            // element, it will add itself again
            MutList.clear(waitingGetters)
        }

        ///
        /// Signals and clears the waiting putters.
        /// The channel lock is expected to be held, and will be unlocked on return.
        ///
        def onGetComplete(c: MpmcAdmin): Unit \ IO =
            let MpmcAdmin.MpmcAdmin(_, channelLock, unBuffered, _, _, _, rendezvous, waitingPutters) = c;

            // In the unbuffered case, rendezvous with the putter from which we just received a value.
            if (unBuffered) { discard rendezvous.await() };

            // Signal waiting setters that the channel has space
            waitingPutters.signalAll();
            // Since there is only one condition there is no cleaning up to do.

            // Unlock the channel
            unlock(channelLock)

        // ------------- Helper Methods --------------------------------------------

        ///
        /// Returns a fresh lock with the fairness policy `fair`.
        ///
        def newLock(fair: Bool): ReentrantLock \ IO =
            ReentrantLock.ReentrantLock(new JReentrantLock(fair))

        ///
        /// Returns a fresh condition bound to `l`.
        ///
        def newCondition(l: ReentrantLock): Condition \ IO =
            let ReentrantLock.ReentrantLock(jl) = l;
            jl.newCondition()

        ///
        /// Acquires `l`, blocking until it is available.
        ///
        def lock(l: ReentrantLock): Unit \ IO =
            let ReentrantLock.ReentrantLock(jl) = l;
            jl.lock()

        ///
        /// Releases `l`.
        ///
        /// The lock is expected to be held.
        ///
        def unlock(l: ReentrantLock): Unit \ IO =
            let ReentrantLock.ReentrantLock(jl) = l;
            jl.unlock()

    }

}
