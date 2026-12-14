/*
 *  Copyright 2023 Stephen Tetley
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Functions for converting between Flix and Java values and collections.
///
pub mod Adaptor {

    import java.lang.Object
    import java.util.ArrayList
    import java.util.Collection
    import java.util.Comparator
    import java.util.{Iterator => JIterator}
    import java.util.LinkedList
    import java.util.{List => JList}
    import java.util.{Map => JMap}
    import java.util.{Map$Entry => Entry}
    import java.util.Optional
    import java.util.{Set => JSet}
    import java.util.TreeMap
    import java.util.TreeSet
    import java.util.stream.BaseStream
    import java.util.stream.Stream

    ///
    /// Returns a comparator for elements of type `a`.
    ///
    /// The comparator is backed by the ordering on `a`.
    ///
    pub def comparator(_: Proxy[a]): Comparator[a] \ IO with Order[a] =
        new Comparator[a] {
            def compare(_this: Comparator[a], t: a, u: a): Int32 =
                Order.compare(t, u) |> Comparison.toInt32
        }

    ///
    /// Returns the given Java Optional as a Flix Option.
    ///
    pub def fromOptional(o: Optional[a]): Option[a] =
        if (o.isPresent()) {
            let o1 = o.get();
            Some(o1)
        } else
            None

    ///
    /// Returns the given Java `Map.Entry` as a Flix tuple.
    ///
    pub def fromMapEntry(e: Entry[k, v]): (k, v) =
        let k1 = e.getKey();
        let v1 = e.getValue();
        (k1, v1)

    ///
    /// Returns all elements in the given Java List as a Flix List.
    ///
    pub def fromList(l: JList[a]): List[a] =
        let iter = unsafe IO { l.iterator() };
        def loop(acc) =
            if (iter.hasNext())
                loop(iter.next() :: acc)
            else
                List.reverse(acc);
        unsafe IO { loop(Nil) }

    ///
    /// Returns a Flix Iterator of the elements in the given Java List.
    ///
    pub def fromListToIterator(rc: Region[r], l: JList[a]): Iterator[a, { Read[r], Write[r] }, r] \ Write[r] =
        def iterator(x) = unsafe IO as Write[r] { x.iterator() };
        iterator(l) |> fromIterator(rc, (Proxy.Proxy: Proxy[a]))

    ///
    /// Returns all elements in the given Java Set as a Flix Set.
    ///
    /// WARNING: The Flix Set will use the ordering defined on `a`.
    ///
    pub def fromSet(s: JSet[a]): Set[a] with Order[a] =
        let iter = unsafe IO { s.iterator() };
        def loop(acc) =
            if (iter.hasNext())
                loop(Set.insert(iter.next(), acc))
            else
                acc;
        unsafe IO { loop(Set.empty()) }

    ///
    /// Returns a Flix Iterator of the elements in the given Java Set.
    ///
    pub def fromSetToIterator(rc: Region[r], s: JSet[a]): Iterator[a, { Read[r], Write[r] }, r] \ Write[r] =
        def iterator(x) = unsafe IO as Write[r] { x.iterator() };
        iterator(s) |> fromIterator(rc, (Proxy.Proxy: Proxy[a]))

    ///
    /// Returns all key-value pairs in the given Java Map as a Flix Map.
    ///
    /// WARNING: The Flix Map will use the ordering defined on `k`.
    ///
    pub def fromMap(m: JMap[k, v]): Map[k, v] with Order[k] =
        let iter = unsafe IO { m.entrySet().iterator() };
        def loop(acc) =
            if (iter.hasNext())
                let (k, v) = fromMapEntry(iter.next());
                loop(Map.insert(k, v, acc))
            else
                acc;
        unsafe IO { loop(Map.empty()) }

    ///
    /// Returns a Flix Iterator of the key-value pairs in the given Java Map.
    ///
    pub def fromMapToIterator(rc: Region[r], m: JMap[k, v]): Iterator[(k, v), { Read[r], Write[r] }, r] \ Write[r] =
        def entrySet(x) = unsafe IO as Write[r] { x.entrySet() };
        def iterator(x) = unsafe IO as Write[r] { x.iterator() };
        def hasNext(x) = unsafe IO as Read[r] { x.hasNext() };
        def next(x) = unsafe IO as { Read[r], Write[r] } { x.next() };
        let entries = entrySet(m);
        let iter = iterator(entries);
        let getNext = () -> match hasNext(iter) {
            case true => {
                let entry = next(iter);
                let (k, v) = fromMapEntry(entry);
                Some((k, v))
            }
            case false => None
        };
        Iterator.unfoldWithIter(rc, getNext)

    ///
    /// Returns a fresh Flix `Iterator` from the Java iterator `iter`.
    ///
    pub def fromIterator(rc: Region[r], _: Proxy[a], iter: JIterator[a]): Iterator[a, { Read[r], Write[r] }, r] =
        def hasNext(x) = unsafe IO as Read[r] { x.hasNext() };
        def next(x) = unsafe IO as { Read[r], Write[r] } { x.next() };
        let step = () -> {
            match hasNext(iter) {
                case true  => next(iter) |> Some
                case false => None
            }
        };
        let iterF = () -> (step());
        Iterator.unfoldWithIter(rc, iterF)

    ///
    /// Returns a Flix Iterator of the elements in the given Java Stream.
    ///
    pub def fromStreamToIterator(rc: Region[r], strm: Stream[a]): Iterator[a, { Read[r], Write[r] }, r] \ Write[r] =
        let baseStream: BaseStream[a, Stream[a]] = checked_cast(strm);
        let iter = unsafe IO as Write[r] { baseStream.iterator() };
        Adaptor.fromIterator(rc, (Proxy.Proxy: Proxy[a]), iter)

    ///
    /// Returns a Flix Iterator of the elements in the given Java Collection.
    ///
    pub def fromCollectionToIterator(rc: Region[r], col: Collection[a]): Iterator[a, { Read[r], Write[r] }, r] \ Write[r] =
        let iter = unsafe IO as Write[r] { col.iterator() };
        Adaptor.fromIterator(rc, (Proxy.Proxy: Proxy[a]), iter)

    ///
    /// Returns the `o` as a new Java `Optional`.
    ///
    pub def toOptional(o: Option[a]): Optional[a] \ IO =
        match o {
            case None    => Optional.empty()
            case Some(a) => Optional.of(a)
        }

    ///
    /// Returns the key-value pair `p` as a new Java `Map.Entry`.
    ///
    pub def toMapEntry(p: (k, v)): Entry[k, v] \ IO =
        let (k, v) = p;
        JMap.entry(k, v)

    ///
    /// Alias for `toArrayList`.
    ///
    pub def toList(ma: m): JList[a] \ (IO + ForEach.Aef[m]) with ForEach[m] where ForEach.Elm[m] ~ a =
        checked_cast(toArrayList(ma))

    ///
    /// Returns the elements of the given collection `ma` as a new Java `ArrayList`.
    ///
    /// Creates a fresh `ArrayList` and copies all elements in `ma` into it.
    ///
    pub def toArrayList(ma: m): ArrayList[a] \ (IO + ForEach.Aef[m]) with ForEach[m] where ForEach.Elm[m] ~ a =
        let alist: ArrayList[a] = new ArrayList();
        foreach (x <- ma) {
            discard alist.add(x)
        };
        alist

    ///
    /// Returns the elements of the given collection `ma` as a new Java `LinkedList`.
    ///
    /// Creates a fresh `LinkedList` and copies all elements in `ma` into it.
    ///
    pub def toLinkedList(ma: m): LinkedList[a] \ (IO + ForEach.Aef[m]) with ForEach[m] where ForEach.Elm[m] ~ a =
        let llist: LinkedList[a] = new LinkedList();
        foreach (x <- ma) {
            discard llist.add(x)
        };
        llist

    ///
    /// Alias for `toTreeSet`.
    ///
    pub def toSet(ma: m): JSet[a] \ (IO + ForEach.Aef[m]) with Order[a], ForEach[m] where ForEach.Elm[m] ~ a = checked_cast(toTreeSet(ma))

    ///
    /// Returns the elements of the given collection `ma` as a new `TreeSet`.
    ///
    pub def toTreeSet(ma: m): TreeSet[a] \ (IO + ForEach.Aef[m]) with Order[a], ForEach[m] where ForEach.Elm[m] ~ a =
        let tset: TreeSet[a] = new TreeSet();
        foreach (x <- ma) {
            discard tset.add(x)
        };
        tset

    ///
    /// Alias for `toTreeMap`.
    ///
    pub def toMap(m: m): JMap[k, v] \ (IO + ForEach.Aef[m]) with Order[k], ForEach[m] where ForEach.Elm[m] ~ (k, v) = checked_cast(toTreeMap(m))

    ///
    /// Returns all key-value pairs of the given collection `m` as a new `TreeMap`.
    ///
    /// If a key occurs more than once in `m`, its last value is kept.
    ///
    /// The `TreeMap` uses a `Comparator` constructed from the `Order` on `k`.
    ///
    pub def toTreeMap(m: m): TreeMap[k, v] \ (IO + ForEach.Aef[m]) with Order[k], ForEach[m] where ForEach.Elm[m] ~ (k, v) =
        let tmap: TreeMap[k, v] = new TreeMap();
        foreach ((k, v) <- m) {
            discard tmap.put(k, v)
        };
        tmap

}
