using System;

namespace SuperstringSolutions.HSNet.STG
{
    /// <summary>
    /// DOTNET_REF — wraps a .NET object as a Haskell CLOSURE.
    /// Used by the .NET interop layer to pass .NET objects through the STG runtime.
    /// </summary>
    public class DOTNET_REF : CLOSURE
    {
        public object Value;

        public DOTNET_REF(object val)
        {
            Value = val;
        }

        public override CLOSURE ENTER => this;
        public override CLOSURE EVAL() => this;

        public override string ToString()
        {
            return Value?.ToString() ?? "null";
        }
    }
}
