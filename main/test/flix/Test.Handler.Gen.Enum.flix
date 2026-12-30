mod Test.Handler.Gen.Enum {

    use Assert.assertEq;

    eff Gen {
        def gen(): Option[Int32]
    }

    def generator(): Unit \ Gen =
        discard Gen.gen(); generator()

    def sample(limit: Int32): List[Option[Int32]] =
        region rc {
            let counter = Ref.fresh(rc, Some(0));
            run {
                generator(); Nil
            } with handler Gen {
                def gen(k) =
                    let i = getAndInc(counter);
                    if (i == limit) Nil else Some(i) :: k(Some(i))
            }
        }

    def getAndInc(r: Ref[Option[Int32], r]): Int32 \ Read[r] + Write[r] =
        match Ref.get(r) {
            case Some(i) =>
                Ref.put(Some(i + 1), r);
                i
            case None => bug!("unreachable")
        }

    def range(a: Int32, b: Int32): List[Option[Int32]] =
        List.unfold(i -> if (i >= b) None else Some((Some(i), i + 1)), a)

    @Test
    def testSample01(): Unit \ Assert =
        assertEq(expected = Nil, sample(0))

    @Test
    def testSample02(): Unit \ Assert =
        assertEq(expected = Some(0) :: Nil, sample(1))

    @Test
    def testSample03(): Unit \ Assert =
        assertEq(expected = Some(0) :: Some(1) :: Nil, sample(2))

    @Test
    def testSample04(): Unit \ Assert =
        assertEq(expected = Some(0) :: Some(1) :: Some(2) :: Nil, sample(3))

    @Test
    def testSample05(): Unit \ Assert =
        assertEq(expected = Some(0) :: Some(1) :: Some(2) :: Some(3) :: Nil, sample(4))

    @Test
    def testSample06(): Unit \ Assert =
        assertEq(expected = Some(0) :: Some(1) :: Some(2) :: Some(3) :: Some(4) :: Nil, sample(5))

    @Test
    def testSample07(): Unit \ Assert =
        assertEq(expected = Some(0) :: Some(1) :: Some(2) :: Some(3) :: Some(4) :: Some(5) :: Nil, sample(6))

    @Test
    def testSample08(): Unit \ Assert =
        assertEq(expected = range(0, 10), sample(10))

    @Test
    def testSample09(): Unit \ Assert =
        assertEq(expected = range(0, 100), sample(100))

}
