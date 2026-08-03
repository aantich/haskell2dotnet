using NUnit.Framework;
using SuperstringSolutions.HSNet.STG;

namespace rts.tests
{
    [TestFixture]
    public class PrimopsTests
    {
        // ============================================================
        // Int# arithmetic
        // ============================================================
        [Test]
        public void PlusHash_AddsIntegers()
        {
            var a = new CONPRIM<int>(3);
            var b = new CONPRIM<int>(4);
            var result = (CONPRIM<int>)PRIMOPS.PlusHash(a, b);
            Assert.That(result.Val, Is.EqualTo(7));
        }

        [Test]
        public void MinusHash_SubtractsIntegers()
        {
            var a = new CONPRIM<int>(10);
            var b = new CONPRIM<int>(3);
            var result = (CONPRIM<int>)PRIMOPS.MinusHash(a, b);
            Assert.That(result.Val, Is.EqualTo(7));
        }

        [Test]
        public void StarHash_MultipliesIntegers()
        {
            var a = new CONPRIM<int>(6);
            var b = new CONPRIM<int>(7);
            var result = (CONPRIM<int>)PRIMOPS.StarHash(a, b);
            Assert.That(result.Val, Is.EqualTo(42));
        }

        [Test]
        public void QuotIntHash_DividesIntegers()
        {
            var a = new CONPRIM<int>(10);
            var b = new CONPRIM<int>(3);
            var result = (CONPRIM<int>)PRIMOPS.quotIntHash(a, b);
            Assert.That(result.Val, Is.EqualTo(3));
        }

        [Test]
        public void RemIntHash_RemaindersIntegers()
        {
            var a = new CONPRIM<int>(10);
            var b = new CONPRIM<int>(3);
            var result = (CONPRIM<int>)PRIMOPS.remIntHash(a, b);
            Assert.That(result.Val, Is.EqualTo(1));
        }

        [Test]
        public void NegateIntHash_NegatesInteger()
        {
            var a = new CONPRIM<int>(5);
            var result = (CONPRIM<int>)PRIMOPS.negateIntHash(a);
            Assert.That(result.Val, Is.EqualTo(-5));
        }

        // ============================================================
        // Int# comparisons
        // ============================================================
        [Test]
        public void EqEqHash_Equal_Returns1()
        {
            var result = (CONPRIM<int>)PRIMOPS.EqEqHash(new CONPRIM<int>(5), new CONPRIM<int>(5));
            Assert.That(result.Val, Is.EqualTo(1));
        }

        [Test]
        public void EqEqHash_NotEqual_Returns0()
        {
            var result = (CONPRIM<int>)PRIMOPS.EqEqHash(new CONPRIM<int>(5), new CONPRIM<int>(3));
            Assert.That(result.Val, Is.EqualTo(0));
        }

        [Test]
        public void GTHash_Greater_Returns1()
        {
            var result = (CONPRIM<int>)PRIMOPS.GTHash(new CONPRIM<int>(5), new CONPRIM<int>(3));
            Assert.That(result.Val, Is.EqualTo(1));
        }

        [Test]
        public void LTHash_Less_Returns1()
        {
            var result = (CONPRIM<int>)PRIMOPS.LTHash(new CONPRIM<int>(3), new CONPRIM<int>(5));
            Assert.That(result.Val, Is.EqualTo(1));
        }

        // ============================================================
        // tagToEnum# and seq#
        // ============================================================
        [Test]
        public void TagToEnumHash_ZeroBased_To_OneBased()
        {
            // GHC tags are 0-based, CON tags are 1-based
            var tag0 = (CON)PRIMOPS.tagToEnumHash(new CONPRIM<int>(0));
            Assert.That(tag0.__CONSTAG__, Is.EqualTo(1));

            var tag1 = (CON)PRIMOPS.tagToEnumHash(new CONPRIM<int>(1));
            Assert.That(tag1.__CONSTAG__, Is.EqualTo(2));
        }

        [Test]
        public void SeqHash_ForcesAndReturnsUnboxedTuple()
        {
            var thunk = new CONPRIM<int>(42);
            var result = (UNBOXED_TUPLE)PRIMOPS.seqHash(thunk, STATE_TOKEN.Instance);
            Assert.That(result.Fields.Length, Is.EqualTo(1));
            Assert.That(((CONPRIM<int>)result.Fields[0]).Val, Is.EqualTo(42));
        }

        // ============================================================
        // String operations
        // ============================================================
        [Test]
        public void UnpackCStringHash_BuildsCharList()
        {
            var list = PRIMOPS.unpackCStringHash("abc");
            string result = PRIMOPS.ClosureListToString(list);
            Assert.That(result, Is.EqualTo("abc"));
        }

        [Test]
        public void UnpackCStringHash_EmptyString()
        {
            var list = PRIMOPS.unpackCStringHash("");
            // Should be empty list: CON(1, [])
            Assert.That(list, Is.InstanceOf<CON>());
            Assert.That(((CON)list).__CONSTAG__, Is.EqualTo(1));
        }

        [Test]
        public void AppendStringHash_ConcatenatesLists()
        {
            var xs = PRIMOPS.unpackCStringHash("Hello ");
            var ys = PRIMOPS.unpackCStringHash("World");
            var result = PRIMOPS.appendStringHash(xs, ys);
            Assert.That(PRIMOPS.ClosureListToString(result), Is.EqualTo("Hello World"));
        }
    }
}
