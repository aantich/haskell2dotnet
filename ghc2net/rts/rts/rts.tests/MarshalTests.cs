using NUnit.Framework;
using SuperstringSolutions.HSNet.STG;

namespace rts.tests
{
    [TestFixture]
    public class MarshalTests
    {
        // ============================================================
        // ToHaskell: .NET → CLOSURE
        // ============================================================
        [Test]
        public void ToHaskell_Int_ReturnsCONPRIM()
        {
            var result = Marshal.ToHaskell(42);
            Assert.That(result, Is.InstanceOf<CONPRIM<int>>());
            Assert.That(((CONPRIM<int>)result).Val, Is.EqualTo(42));
        }

        [Test]
        public void ToHaskell_Char_ReturnsCONPRIM()
        {
            var result = Marshal.ToHaskell('x');
            Assert.That(result, Is.InstanceOf<CONPRIM<char>>());
            Assert.That(((CONPRIM<char>)result).Val, Is.EqualTo('x'));
        }

        [Test]
        public void ToHaskell_Double_ReturnsCONPRIM()
        {
            var result = Marshal.ToHaskell(3.14);
            Assert.That(result, Is.InstanceOf<CONPRIM<double>>());
            Assert.That(((CONPRIM<double>)result).Val, Is.EqualTo(3.14));
        }

        [Test]
        public void ToHaskell_Bool_ReturnsCON()
        {
            var trueResult = (CON)Marshal.ToHaskell(true);
            Assert.That(trueResult.__CONSTAG__, Is.EqualTo(2)); // True = tag 2

            var falseResult = (CON)Marshal.ToHaskell(false);
            Assert.That(falseResult.__CONSTAG__, Is.EqualTo(1)); // False = tag 1
        }

        [Test]
        public void ToHaskell_String_ReturnsCharList()
        {
            var result = Marshal.ToHaskell("hello");
            string str = PRIMOPS.ClosureListToString(result);
            Assert.That(str, Is.EqualTo("hello"));
        }

        [Test]
        public void ToHaskell_Null_ReturnsUnit()
        {
            var result = (CON)Marshal.ToHaskell(null);
            Assert.That(result.__CONSTAG__, Is.EqualTo(1)); // ()
        }

        [Test]
        public void ToHaskell_Object_ReturnsDOTNET_REF()
        {
            var obj = new System.Text.StringBuilder();
            var result = Marshal.ToHaskell(obj);
            Assert.That(result, Is.InstanceOf<DOTNET_REF>());
            Assert.That(((DOTNET_REF)result).Value, Is.SameAs(obj));
        }

        // ============================================================
        // FromHaskell: CLOSURE → .NET
        // ============================================================
        [Test]
        public void FromHaskell_CONPRIM_Int()
        {
            var cl = new CONPRIM<int>(42);
            Assert.That(Marshal.FromHaskell(cl), Is.EqualTo(42));
        }

        [Test]
        public void FromHaskell_DOTNET_REF()
        {
            var obj = new System.Text.StringBuilder("test");
            var cl = new DOTNET_REF(obj);
            Assert.That(Marshal.FromHaskell(cl), Is.SameAs(obj));
        }

        // ============================================================
        // Round-trip: .NET → CLOSURE → .NET
        // ============================================================
        [Test]
        public void RoundTrip_Int()
        {
            int original = 42;
            var closure = Marshal.ToHaskell(original);
            var back = Marshal.FromHaskell(closure);
            Assert.That(back, Is.EqualTo(original));
        }

        [Test]
        public void RoundTrip_Object()
        {
            var original = new System.Text.StringBuilder("test");
            var closure = Marshal.ToHaskell(original);
            var back = Marshal.FromHaskell(closure);
            Assert.That(back, Is.SameAs(original));
        }

        // ============================================================
        // String conversion helpers
        // ============================================================
        [Test]
        public void HaskellListToString_RoundTrip()
        {
            string original = "Hello, World!";
            var haskellList = Marshal.StringToHaskellList(original);
            string result = Marshal.HaskellListToString(haskellList);
            Assert.That(result, Is.EqualTo(original));
        }
    }
}
