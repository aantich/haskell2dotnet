using System;
using NUnit.Framework;
using SuperstringSolutions.HSNet.STG;

namespace rts.tests
{
    [TestFixture]
    public class StgTests
    {
        // ============================================================
        // STG.EVAL
        // ============================================================
        [Test]
        public void EVAL_CON_ReturnsSelf()
        {
            var con = new CON(1, CLOSURE.EMPTY);
            var result = STG.EVAL(con);
            Assert.That(result, Is.SameAs(con));
        }

        [Test]
        public void EVAL_Null_Throws()
        {
            Assert.Throws<Exception>(() => STG.EVAL(null));
        }

        // ============================================================
        // STG.APPLY — exact application
        // ============================================================
        [Test]
        public void APPLY_ExactArity_CallsFunction()
        {
            var fun = new FUN(CLOSURE.EMPTY, 2, (fv, args) =>
            {
                int a = ((CONPRIM<int>)args[0]).Val;
                int b = ((CONPRIM<int>)args[1]).Val;
                return new CONPRIM<int>(a + b);
            });
            var result = STG.APPLY(fun, new CLOSURE[] { new CONPRIM<int>(3), new CONPRIM<int>(4) });
            Assert.That(((CONPRIM<int>)result).Val, Is.EqualTo(7));
        }

        // ============================================================
        // STG.APPLY — under-application (partial application)
        // ============================================================
        [Test]
        public void APPLY_UnderApplication_CreatesPAP()
        {
            var fun = new FUN(CLOSURE.EMPTY, 2, (fv, args) =>
            {
                int a = ((CONPRIM<int>)args[0]).Val;
                int b = ((CONPRIM<int>)args[1]).Val;
                return new CONPRIM<int>(a + b);
            });
            var pap = STG.APPLY(fun, new CLOSURE[] { new CONPRIM<int>(3) });
            Assert.That(pap, Is.InstanceOf<PAP>());

            // Apply remaining arg
            var result = ((PAP)pap).Call(new CLOSURE[] { new CONPRIM<int>(4) });
            Assert.That(((CONPRIM<int>)result).Val, Is.EqualTo(7));
        }

        // ============================================================
        // STG.APPLY — over-application
        // ============================================================
        [Test]
        public void APPLY_OverApplication_AppliesRemaining()
        {
            // A function that returns another function
            var inner = new FUN(CLOSURE.EMPTY, 1, (fv, args) =>
            {
                int x = ((CONPRIM<int>)args[0]).Val;
                return new CONPRIM<int>(x * 2);
            });
            var outer = new FUN(CLOSURE.EMPTY, 1, (fv, args) => inner);

            // Apply with 2 args: first consumed by outer, second by inner
            var result = STG.APPLY(outer, new CLOSURE[] { new CONPRIM<int>(0), new CONPRIM<int>(5) });
            Assert.That(((CONPRIM<int>)result).Val, Is.EqualTo(10));
        }

        // ============================================================
        // THUNK — memoization
        // ============================================================
        [Test]
        public void THUNK_Memoizes()
        {
            int callCount = 0;
            var thunk = new THUNK(CLOSURE.EMPTY, fv =>
            {
                callCount++;
                return new CONPRIM<int>(42);
            });

            var first = thunk.ENTER;
            var second = thunk.ENTER;

            Assert.That(callCount, Is.EqualTo(1));
            Assert.That(((CONPRIM<int>)first).Val, Is.EqualTo(42));
            Assert.That(first, Is.SameAs(second));
        }

        [Test]
        public void THUNK_BlackholeDetection()
        {
            // This would be an infinite loop — should throw
            THUNK selfRef = null;
            selfRef = new THUNK(CLOSURE.EMPTY, fv => selfRef.ENTER);

            Assert.Throws<Exception>(() => { var _ = selfRef.ENTER; });
        }

        // ============================================================
        // FUN — free variables
        // ============================================================
        [Test]
        public void FUN_UsesFreeVars()
        {
            var captured = new CONPRIM<int>(10);
            var fun = new FUN(new CLOSURE[] { captured }, 1, (fv, args) =>
            {
                int x = ((CONPRIM<int>)fv[0]).Val;
                int y = ((CONPRIM<int>)args[0]).Val;
                return new CONPRIM<int>(x + y);
            });

            var result = fun.Call(new CLOSURE[] { new CONPRIM<int>(5) });
            Assert.That(((CONPRIM<int>)result).Val, Is.EqualTo(15));
        }

        // ============================================================
        // CON — constructor
        // ============================================================
        [Test]
        public void CON_StoresTagAndValues()
        {
            var con = new CON(2, new CLOSURE[] { new CONPRIM<int>(1), new CONPRIM<int>(2) });
            Assert.That(con.__CONSTAG__, Is.EqualTo(2));
            Assert.That(con.Vals.Length, Is.EqualTo(2));
            Assert.That(((CONPRIM<int>)con.Vals[0]).Val, Is.EqualTo(1));
        }

        // ============================================================
        // UNBOXED_TUPLE
        // ============================================================
        [Test]
        public void UNBOXED_TUPLE_StoresFields()
        {
            var tup = new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(1), new CONPRIM<int>(2) });
            Assert.That(tup.Fields.Length, Is.EqualTo(2));
        }

        // ============================================================
        // TypeCache
        // ============================================================
        [Test]
        public void TypeCache_ResolvesSystemType()
        {
            var type = TypeCache.ResolveType("System.Text.StringBuilder");
            Assert.That(type, Is.Not.Null);
            Assert.That(type.Name, Is.EqualTo("StringBuilder"));
        }

        [Test]
        public void TypeCache_CachesRepeatedLookups()
        {
            var t1 = TypeCache.ResolveType("System.String");
            var t2 = TypeCache.ResolveType("System.String");
            Assert.That(t1, Is.SameAs(t2));
        }

        [Test]
        public void TypeCache_ThrowsForUnknownType()
        {
            Assert.Throws<Exception>(() => { var _ = TypeCache.ResolveType("Nonexistent.Type.Xyz"); });
        }
    }
}
