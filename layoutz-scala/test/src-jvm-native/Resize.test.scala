package layoutz

import java.util.concurrent.atomic.AtomicInteger

/* Real SIGWINCHs, sent to this process */
class ResizeSpecs extends munit.FunSuite {

  private def eventually(cond: => Boolean): Boolean = {
    val deadline = System.currentTimeMillis() + 2000
    while (!cond && System.currentTimeMillis() < deadline) Thread.sleep(5)
    cond
  }

  test("a resize runs the action, until it is stopped") {
    val first = new AtomicInteger
    val stopFirst = Resize.onResize(() => first.incrementAndGet())
    Resize.raise()
    assert(eventually(first.get == 1))
    stopFirst()

    val second = new AtomicInteger
    val stopSecond = Resize.onResize(() => second.incrementAndGet())
    try {
      Resize.raise()
      assert(eventually(second.get == 1))
      Thread.sleep(100)
      assertEquals(first.get, 1)
    } finally stopSecond()
  }

  test("a burst of resizes arrives, while the heap churns") {
    val n = new AtomicInteger
    val stop = Resize.onResize(() => n.incrementAndGet())
    try {
      (1 to 20).foreach { _ =>
        var junk = List.empty[Array[Byte]]
        (1 to 200).foreach(_ => junk = new Array[Byte](16 * 1024) :: junk)
        System.gc()
        Resize.raise()
      }
      /* Bursts may come as fewer calls, never more */
      assert(eventually(n.get >= 1))
      Thread.sleep(100)
      assert(n.get <= 20, n.get.toString)
    } finally stop()
  }

  test("an action that throws doesn't stop resizes") {
    val n = new AtomicInteger
    val stop = Resize.onResize { () =>
      n.incrementAndGet()
      throw new RuntimeException("boom")
    }
    try {
      Resize.raise()
      assert(eventually(n.get == 1))
      Resize.raise()
      assert(eventually(n.get == 2))
    } finally stop()
  }
}
