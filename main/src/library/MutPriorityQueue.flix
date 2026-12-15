/*
 * Copyright 2023 Xavier deSouza
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Type of mutable priority queues, and its functions.
///
pub mod MutPriorityQueue {

    ///
    /// Type of mutable priority queues.
    ///
    /// Explanation of component types (left to right):
    /// Component 1: The region capability the queue is associated with.
    /// Component 2: A reference to the backing array.
    /// Component 3: A reference to the number of elements in the mutable priority queue.
    ///
    /// The maximum element (if it exists) can always be accessed in constant time.
    ///
    pub struct MutPriorityQueue[a: Type, r: Region] {
        r:          Region[r],
        mut values: Array[a, r],
        mut size:   Int32
    }

    instance Iterable[MutPriorityQueue[a, r1]] {
        type Elm = a
        type Aef = Read[r1]
        pub def iterator(rc: Region[r2], q: MutPriorityQueue[a, r1]): Iterator[a, { Read[r1], Read[r2], Write[r2] }, r2] \ { Read[r1], Write[r2] } = MutPriorityQueue.iterator(rc, q)
    }

    instance ForEach[MutPriorityQueue[a, r]] {
        type Elm = a
        type Aef = Read[r]
        pub def forEach(f: a -> Unit \ ef, q: MutPriorityQueue[a, r]): Unit \ { ef, Read[r] } = MutPriorityQueue.forEach(f, q)
    }

    instance Formattable[MutPriorityQueue[a, r]] with Formattable[a], Order[a] {
        type Aef = { Formattable.Aef[a], Read[r] }

        pub def format(x: MutPriorityQueue[a, r]): RichString \ { Formattable.Aef[a], Read[r] } =
            use RichString.{fromString, joinWith};
            fromString("MutPriorityQueue#{") + joinWith(Formattable.format, fromString(", "), MutPriorityQueue.toList(x)) + fromString("}")
    }

    ///
    /// Constant which stores the minimum capacity of a MutPriorityQueue.
    ///
    pub def minCapacity(): Int32 = 8

    ///
    /// Returns a String representation of the mutable priority queue `mq`.
    ///
    pub def toString(mq: MutPriorityQueue[a, r]): String \ Read[r] with ToString[a] = region rc {
        "MutPriorityQueue {" + (toArray(rc, mq) |> Array.join(", ")) + "}"
    }

    ///
    /// Returns an empty MutPriorityQueue with a default capacity.
    ///
    pub def empty(rc: Region[r]): MutPriorityQueue[a, r] \ Write[r] =
        emptyWithCapacity(rc, minCapacity())

    ///
    /// Returns an empty MutPriorityQueue with the given capacity rounded up to the
    /// default capacity.
    ///
    pub def emptyWithCapacity(rc: Region[r], capacity: Int32): MutPriorityQueue[a, r] \ Write[r] = {
        let flooredCapacity = Int32.max(capacity, minCapacity());
        new MutPriorityQueue @ rc {r = rc, values = Array.empty(rc, flooredCapacity), size = 0}
    }

    ///
    /// Returns the number of elements in `mq`.
    ///
    pub def size(mq: MutPriorityQueue[a, r]): Int32 \ Read[r] =
        mq->size

    ///
    /// Returns whether `mq` is empty.
    ///
    pub def isEmpty(mq: MutPriorityQueue[a, r]): Bool \ Read[r] =
        mq->size == 0

    ///
    /// Returns whether `mq` is non-empty.
    ///
    pub def nonEmpty(mq: MutPriorityQueue[a, r]): Bool \ Read[r] = not isEmpty(mq)

    ///
    /// Optionally returns the top element of `mq`.
    ///
    pub def peek(mq: MutPriorityQueue[a, r]): Option[a] \ Read[r] =
        if (mq->size == 0)
            None
        else
            Some(Array.get(0, mq->values))

    ///
    /// Enqueues an element `x` into a `mq`.
    ///
    pub def enqueue(x: a, mq: MutPriorityQueue[a, r]): Unit \ { Read[r], Write[r] } with Order[a] = {
        expand(mq);
        Array.put(x, mq->size, mq->values);
        heapifyUp(mq->size, mq);
        mq->size = mq->size + 1
    }

    ///
    /// Removes and optionally returns the top element of `mq`.
    ///
    pub def dequeue(mq: MutPriorityQueue[a, r]): Option[a] \ { Read[r], Write[r] } with Order[a] =
        if (mq->size > 0) {
            let top = peek(mq);
            Array.put(Array.get(mq->size - 1, mq->values), 0, mq->values);
            heapifyDown(0, mq);
            mq->size = mq->size - 1;
            top
        } else
            None

    ///
    /// Enqueues each element in `xs` into `mq`.
    ///
    pub def enqueueAll(xs: c, mq: MutPriorityQueue[a, r]): Unit \ { ForEach.Aef[c], Read[r], Write[r] } with Order[a], ForEach[c] where ForEach.Elm[c] ~ a =
        foreach (x <- xs) {
            enqueue(x, mq)
        }

    ///
    /// Applies `f` to every element of `q`.
    ///
    /// The elements are visited in the order of `toList`, which is not the order in which they are dequeued.
    ///
    pub def forEach(f: a -> Unit \ ef, q: MutPriorityQueue[a, r]): Unit \ { ef, Read[r] } = {
        let arr = q->values;
        let size = q->size;
        def loop(i) = {
            if (i < size) {
                f(Array.get(i, arr));
                loop(i + 1)
            }
        };
        loop(0)
    }

    ///
    /// Returns an iterator over `mq`.
    ///
    /// Modifying `mq` during iteration is undefined and not recommended.
    ///
    pub def iterator(rc: Region[r1], mq: MutPriorityQueue[a, r2]): Iterator[a, { Read[r1], Write[r1], Read[r2] }, r1] \ { Write[r1], Read[r2] } =
        let it1 = Iterator.range(rc, 0, mq->size);
        Iterator.map(x -> Array.get(x, mq->values), it1)

    ///
    /// Returns a List representation of `mq`.
    ///
    /// Note that a MutPriorityQueue's element order depends on the order in which the elements were enqueued.
    ///
    pub def toList(mq: MutPriorityQueue[a, r]): List[a] \ Read[r] with Order[a] =
        List.take(mq->size, Array.foldRight((x, acc) -> x :: acc, Nil, mq->values))

    ///
    /// Optionally returns a Nel representation of `mq`.
    ///
    pub def toNel(mq: MutPriorityQueue[a, r]): Option[Nel[a]] \ Read[r] with Order[a] =
        List.toNel(toList(mq))

    ///
    /// Returns an Array representation of `mq`.
    ///
    /// Note that a MutPriorityQueue's element order depends on the order in which the elements were enqueued.
    ///
    pub def toArray(rc: Region[r1], mq: MutPriorityQueue[a, r2]): Array[a, r1] \ { Write[r1], Read[r2] } =
        Array.takeLeft(rc, mq->size, mq->values)

    ///
    /// Returns an Vector representation of `mq`.
    ///
    /// Note that a MutPriorityQueue's element order depends on the order in which the elements were enqueued.
    ///
    pub def toVector(mq: MutPriorityQueue[a, r]): Vector[a] \ Read[r] = region rc {
        toArray(rc, mq) |> Array.toVector
    }

    ///
    /// Reinforces the max heap invariant from `idx` after an element is added to `mq`.
    ///
    def heapifyUp(idx: Int32, mq: MutPriorityQueue[a, r]): Unit \ { Read[r], Write[r] } with Order[a] =
        if (idx != 0) {
            let parentIdx = (idx - 1) / 2;
            let cur = Array.get(idx, mq->values);
            let parent = Array.get(parentIdx, mq->values);
            if (cur > parent) {
                Array.put(parent, idx, mq->values);
                Array.put(cur, parentIdx, mq->values);
                heapifyUp(parentIdx, mq)
            }
        }

    ///
    /// Reinforces the max heap invariant from `idx` after an element is removed from `mq`.
    ///
    def heapifyDown(idx: Int32, mq: MutPriorityQueue[a, r]): Unit \ { Read[r], Write[r] } with Order[a] =
        let size = mq->size;
        let lChildIdx = idx * 2 + 1;
        let rChildIdx = idx * 2 + 2;
        let cur = Array.get(idx, mq->values);
        if (size >= rChildIdx) {
            if (size == rChildIdx) {
                let child = Array.get(lChildIdx, mq->values);
                if (cur < child) {
                    Array.put(child, idx, mq->values);
                    Array.put(cur, lChildIdx, mq->values)
                }
            } else {
                let lChild = Array.get(lChildIdx, mq->values);
                let rChild = Array.get(rChildIdx, mq->values);
                if ((lChild > cur) or (rChild > cur)) {
                    if (lChild > rChild) {
                        Array.put(cur, lChildIdx, mq->values);
                        Array.put(lChild, idx, mq->values);
                        heapifyDown(lChildIdx, mq)
                    } else {
                        Array.put(cur, rChildIdx, mq->values);
                        Array.put(rChild, idx, mq->values);
                        heapifyDown(rChildIdx, mq)
                    }
                }
            }
        }

    ///
    /// Expands the internal array of `mq` if its capacity is full.
    ///
    def expand(mq: MutPriorityQueue[a, r]): Unit \ { Read[r], Write[r] } =
        let oldCapacity = Array.length(mq->values);
        if (oldCapacity == mq->size) {
            let newCapacity = 2 + (oldCapacity * 2);
            let newArr = Array.empty(mq->r, newCapacity);
            Array.forEachWithIndex((idx, x) -> Array.put(x, idx, newArr), mq->values);
            mq->values = newArr
        }

}
