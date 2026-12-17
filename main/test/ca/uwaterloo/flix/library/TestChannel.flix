mod TestChannel {

    use Assert.{assertEq, assertTrue, fail}

    @Test
    def sendRecv01(): Unit \ { Assert, Chan, NonDet } =
        let (tx, rx) = Channel.buffered(1);
        Channel.send(true, tx);
        assertTrue(Channel.recv(rx))

    @Test
    def sendRecv02(): Unit \ { Assert, Chan, NonDet } =
        let (tx, rx) = Channel.buffered(1);
        Channel.send(123, tx);
        assertEq(expected = 123, Channel.recv(rx))

    @Test
    def sendRecv03(): Unit \ { Assert, Chan, NonDet } =
        let (tx, rx) = Channel.buffered(1);
        Channel.send("Hello World!", tx);
        assertEq(expected = "Hello World!", Channel.recv(rx))

    @Test
    def select01(): Unit \ { Assert, Chan, NonDet } =
        let (tx, rx) = Channel.buffered(1);
        Channel.send(2, tx);
        select {
            case i <- recv(rx) => assertEq(expected = 2, i)
        }

    @Test
    def select02(): Unit \ { Assert, Chan, NonDet } =
        let (_, rx): (Sender[Int32], Receiver[Int32]) = Channel.buffered(1);
        select {
            case _ <- recv(rx) => fail("Should not have received from empty channel")
            case _             => () // Success - no channels were ready
        }

    @Test
    def select03(): Unit \ { Assert, Chan, NonDet } =
        let (_, rx1): (Sender[Int32], Receiver[Int32]) = Channel.unbuffered();
        let (tx2, rx2) = Channel.buffered(10);
        Channel.send("hey", tx2);
        select {
            case _ <- recv(rx1) => fail("The channel should be empty")
            case s <- recv(rx2) => assertEq(expected = "hey", s)
        }

}
