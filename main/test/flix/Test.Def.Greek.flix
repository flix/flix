mod Test.Def.Greek {

    use Assert.assertEq
    use Test.Def.Greek.Inner.{inc => φ}

    // A Greek letter is a lowercase letter: it can be used wherever a lowercase name can.
    @Test
    def testGreekParam01(): Unit \ Assert =
        assertEq(expected = 3, rotate(1, 2))

    @Test
    def testGreekDef01(): Unit \ Assert =
        assertEq(expected = 2, σ(1))

    @Test
    def testGreekVar01(): Unit \ Assert =
        let α = 1;
        let αβ = 2;
        assertEq(expected = 3, α + αβ)

    @Test
    def testGreekLambda01(): Unit \ Assert =
        let f = λ -> λ + 1;
        assertEq(expected = 2, f(1))

    // Greek letters, ASCII letters and digits can be mixed in a name.
    @Test
    def testGreekMixed01(): Unit \ Assert =
        let dθ = 1;
        let θMax = 2;
        let θ1 = 3;
        assertEq(expected = 6, dθ + θMax + θ1)

    @Test
    def testGreekTypeVar01(): Unit \ Assert =
        assertEq(expected = 42, id(42))

    @Test
    def testGreekTypeVar02(): Unit \ Assert =
        assertEq(expected = 42, unbox(Box.Box(42)))

    @Test
    def testGreekUse01(): Unit \ Assert =
        assertEq(expected = 2, φ(1))

    @Test
    def testGreekInfix01(): Unit \ Assert =
        assertEq(expected = 3, 1 `rotate` 2)

    @Test
    def testGreekLabel01(): Unit \ Assert =
        let r = { ρ = 1 };
        assertEq(expected = 1, r#ρ)

    enum Box[τ] {
        case Box(τ)
    }

    def rotate(θ: Int32, p: Int32): Int32 = θ + p

    def σ(x: Int32): Int32 = x + 1

    def id(x: α): α = x

    def unbox(b: Box[τ]): τ = match b {
        case Box.Box(μ) => μ
    }

    mod Inner {
        pub def inc(x: Int32): Int32 = x + 1
    }

}
