mod Test.Handler.Gen.Float64 {

    use Assert.assertEq;

    eff Gen {
        def gen(): Float64
    }

    def generator(): Unit \ Gen =
        discard Gen.gen(); generator()

    def sample(limit: Float64): List[Float64] =
        region rc {
            let counter = Ref.fresh(rc, 0.0f64);
            run {
                generator(); Nil
            } with handler Gen {
                def gen(k) =
                    let i = getAndInc(counter);
                    if (i == limit) Nil else i :: k(i)
            }
        }

    def getAndInc(r: Ref[Float64, r]): Float64 \ Read[r] + Write[r] =
        let i = Ref.get(r);
        Ref.put(i + 1.0f64, r);
        i

    def range(a: Float64, b: Float64): List[Float64] =
        List.unfold(i -> if (i >= b) None else Some((i, i + 1.0f64)), a)

    @Test
    def testSample01(): Unit \ Assert =
        assertEq(expected = Nil, sample(0.0f64))

    @Test
    def testSample02(): Unit \ Assert =
        assertEq(expected = 0.0f64 :: Nil, sample(1.0f64))

    @Test
    def testSample03(): Unit \ Assert =
        assertEq(expected = 0.0f64 :: 1.0f64 :: Nil, sample(2.0f64))

    @Test
    def testSample04(): Unit \ Assert =
        assertEq(expected = 0.0f64 :: 1.0f64 :: 2.0f64 :: Nil, sample(3.0f64))

    @Test
    def testSample05(): Unit \ Assert =
        assertEq(expected = 0.0f64 :: 1.0f64 :: 2.0f64 :: 3.0f64 :: Nil, sample(4.0f64))

    @Test
    def testSample06(): Unit \ Assert =
        assertEq(expected = 0.0f64 :: 1.0f64 :: 2.0f64 :: 3.0f64 :: 4.0f64 :: Nil, sample(5.0f64))

    @Test
    def testSample07(): Unit \ Assert =
        assertEq(expected = 0.0f64 :: 1.0f64 :: 2.0f64 :: 3.0f64 :: 4.0f64 :: 5.0f64 :: Nil, sample(6.0f64))

    @Test
    def testSample08(): Unit \ Assert =
        assertEq(expected = range(0.0f64, 10.0f64), sample(10.0f64))

    @Test
    def testSample09(): Unit \ Assert =
        assertEq(expected = range(0.0f64, 100.0f64), sample(100.0f64))

}
