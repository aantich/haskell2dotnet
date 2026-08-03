using System.Runtime.ExceptionServices;
using System.Text;

namespace HsNet.Runtime;

public delegate Closure EntryCode(Closure[] freeVariables, Closure[] arguments);

public abstract class Closure
{
    public virtual Closure Enter() => this;
}

public sealed class FunctionClosure : Closure
{
    private readonly Closure[] _freeVariables;
    private readonly EntryCode _code;

    internal FunctionClosure(int arity, Closure[] freeVariables, EntryCode code)
    {
        ArgumentOutOfRangeException.ThrowIfNegative(arity);
        Arity = arity;
        _freeVariables = freeVariables;
        _code = code;
    }

    public int Arity { get; }

    internal Closure InvokeExact(Closure[] arguments) => _code(_freeVariables, arguments);
}

public sealed class PartialApplicationClosure : Closure
{
    internal PartialApplicationClosure(Closure function, Closure[] arguments)
    {
        Function = function;
        Arguments = arguments;
    }

    internal Closure Function { get; }
    internal Closure[] Arguments { get; }
}

public sealed class ThunkClosure : Closure
{
    private readonly Closure[] _freeVariables;
    private readonly EntryCode _code;
    private readonly object _gate = new();
    private int _state;
    private int _evaluatingThread;
    private Closure? _value;
    private ExceptionDispatchInfo? _failure;

    internal ThunkClosure(Closure[] freeVariables, EntryCode code)
    {
        _freeVariables = freeVariables;
        _code = code;
    }

    public int EvaluationCount { get; private set; }

    public override Closure Enter()
    {
        lock (_gate)
        {
            while (_state == 1)
            {
                if (_evaluatingThread == Environment.CurrentManagedThreadId)
                    throw new InvalidOperationException("blackhole: thunk re-entered while being evaluated");
                Monitor.Wait(_gate);
            }
            if (_state == 2) return _value!;
            if (_state == 3) _failure!.Throw();
            _state = 1;
            _evaluatingThread = Environment.CurrentManagedThreadId;
            EvaluationCount++;
        }

        try
        {
            Closure value = _code(_freeVariables, RuntimeOps.EmptyArguments).Enter();
            lock (_gate)
            {
                _value = value;
                _state = 2;
                _evaluatingThread = 0;
                Monitor.PulseAll(_gate);
                return value;
            }
        }
        catch (Exception exception)
        {
            lock (_gate)
            {
                _failure = ExceptionDispatchInfo.Capture(exception);
                _state = 3;
                _evaluatingThread = 0;
                Monitor.PulseAll(_gate);
            }
            throw;
        }
    }
}

public sealed class ConstructorClosure : Closure
{
    internal ConstructorClosure(int tag, Closure[] fields)
    {
        if (tag <= 0) throw new ArgumentOutOfRangeException(nameof(tag));
        Tag = tag;
        Fields = fields;
    }

    public int Tag { get; }
    public Closure[] Fields { get; }
}

public sealed class IndirectionClosure : Closure
{
    private Closure? _target;

    internal void Backpatch(Closure target)
    {
        ArgumentNullException.ThrowIfNull(target);
        if (Interlocked.CompareExchange(ref _target, target, null) is not null)
            throw new InvalidOperationException("top-level indirection was initialized twice");
    }

    public override Closure Enter() => (_target ?? throw new InvalidOperationException("top-level indirection entered before initialization")).Enter();

    public Closure Target => _target ?? throw new InvalidOperationException("top-level indirection has not been initialized");
}

public sealed class IntValue(long value) : Closure
{
    public long Value { get; } = value;
    public override string ToString() => Value.ToString(System.Globalization.CultureInfo.InvariantCulture);
}

public sealed class WordValue(ulong value) : Closure
{
    public ulong Value { get; } = value;
    public override string ToString() => Value.ToString(System.Globalization.CultureInfo.InvariantCulture);
}

public sealed class CharValue(int value) : Closure
{
    public int Value { get; } = value is >= 0 and <= 0x10ffff ? value : throw new ArgumentOutOfRangeException(nameof(value));
    public override string ToString() => char.ConvertFromUtf32(Value);
}

public sealed class FloatValue(float value) : Closure
{
    public float Value { get; } = value;
    public override string ToString() => Value.ToString(System.Globalization.CultureInfo.InvariantCulture);
}

public sealed class DoubleValue(double value) : Closure
{
    public double Value { get; } = value;
    public override string ToString() => Value.ToString(System.Globalization.CultureInfo.InvariantCulture);
}

public sealed class StringValue(string value) : Closure
{
    public string Value { get; } = value;
    public override string ToString() => Value;
}

public sealed class UnboxedTupleValue(Closure[] fields) : Closure
{
    public Closure[] Fields { get; } = fields;
}

public sealed class StateToken : Closure
{
    internal StateToken() { }
    public static StateToken Instance { get; } = new();
}

public static class RuntimeFactory
{
    public static Closure Function(int arity, Closure[] freeVariables, EntryCode code) => new FunctionClosure(arity, freeVariables, code);
    public static Closure Thunk(Closure[] freeVariables, EntryCode code) => new ThunkClosure(freeVariables, code);
    public static Closure Constructor(int tag, Closure[] fields) => new ConstructorClosure(tag, fields);
    public static Closure UnboxedTuple(Closure[] fields) => new UnboxedTupleValue(fields);
    public static Closure Indirection() => new IndirectionClosure();
    public static void Backpatch(Closure indirection, Closure target) => ((IndirectionClosure)indirection).Backpatch(target);
}

public static class RuntimeValues
{
    public static Closure Int(long value) => new IntValue(value);
    public static Closure Word(long value) => new WordValue(unchecked((ulong)value));
    public static Closure Char(int value) => new CharValue(value);
    public static Closure Float(float value) => new FloatValue(value);
    public static Closure Double(double value) => new DoubleValue(value);
    public static Closure String(string value) => new StringValue(value);
    public static Closure Utf8(byte[] value) => new StringValue(Encoding.UTF8.GetString(value));
    public static Closure State() => StateToken.Instance;
}

public static class RuntimeOps
{
    public static readonly Closure[] EmptyArguments = [];

    public static Closure Enter(Closure value) => value.Enter();

    public static Closure Apply(Closure function, Closure[] arguments)
    {
        Closure entered = function.Enter();
        if (entered is PartialApplicationClosure partial)
            return Apply(partial.Function, Concat(partial.Arguments, arguments));
        if (entered is not FunctionClosure callable)
            throw new InvalidOperationException($"attempted to apply non-function value {entered.GetType().FullName}");
        if (arguments.Length < callable.Arity)
            return new PartialApplicationClosure(callable, arguments);
        if (arguments.Length == callable.Arity)
            return callable.InvokeExact(arguments);

        Closure[] exact = arguments[..callable.Arity];
        Closure[] remaining = arguments[callable.Arity..];
        return Apply(callable.InvokeExact(exact), remaining);
    }

    public static int ConstructorTag(Closure value) => ((ConstructorClosure)value.Enter()).Tag;
    public static Closure ConstructorField(Closure value, int index) => ((ConstructorClosure)value.Enter()).Fields[index];
    public static long Int(Closure value) => ((IntValue)value.Enter()).Value;
    public static long Word(Closure value) => unchecked((long)((WordValue)value.Enter()).Value);
    public static int Char(Closure value) => ((CharValue)value.Enter()).Value;
    public static float Float(Closure value) => ((FloatValue)value.Enter()).Value;
    public static double Double(Closure value) => ((DoubleValue)value.Enter()).Value;
    public static string String(Closure value) => ((StringValue)value.Enter()).Value;
    public static int ThunkEvaluationCount(Closure value) => ((ThunkClosure)value).EvaluationCount;
    public static Closure IndirectionTarget(Closure value) => ((IndirectionClosure)value).Target;
    public static Closure PatternMatchFailure() => throw new InvalidOperationException("non-exhaustive Haskell pattern match");

    private static Closure[] Concat(Closure[] first, Closure[] second)
    {
        var result = new Closure[first.Length + second.Length];
        Array.Copy(first, result, first.Length);
        Array.Copy(second, 0, result, first.Length, second.Length);
        return result;
    }
}

public static class RuntimePrimOps
{
    public static Closure AddInt(Closure left, Closure right) => RuntimeValues.Int(unchecked(RuntimeOps.Int(left) + RuntimeOps.Int(right)));
    public static Closure SubtractInt(Closure left, Closure right) => RuntimeValues.Int(unchecked(RuntimeOps.Int(left) - RuntimeOps.Int(right)));
    public static Closure MultiplyInt(Closure left, Closure right) => RuntimeValues.Int(unchecked(RuntimeOps.Int(left) * RuntimeOps.Int(right)));
    public static Closure QuotientInt(Closure left, Closure right) => RuntimeValues.Int(RuntimeOps.Int(left) / RuntimeOps.Int(right));
    public static Closure RemainderInt(Closure left, Closure right) => RuntimeValues.Int(RuntimeOps.Int(left) % RuntimeOps.Int(right));
    public static Closure EqualInt(Closure left, Closure right) => RuntimeValues.Int(RuntimeOps.Int(left) == RuntimeOps.Int(right) ? 1 : 0);
    public static Closure LessInt(Closure left, Closure right) => RuntimeValues.Int(RuntimeOps.Int(left) < RuntimeOps.Int(right) ? 1 : 0);
    public static Closure GreaterInt(Closure left, Closure right) => RuntimeValues.Int(RuntimeOps.Int(left) > RuntimeOps.Int(right) ? 1 : 0);
    public static Closure AddWord(Closure left, Closure right) => RuntimeValues.Word(unchecked(RuntimeOps.Word(left) + RuntimeOps.Word(right)));
    public static Closure AndWord(Closure left, Closure right) => RuntimeValues.Word(RuntimeOps.Word(left) & RuntimeOps.Word(right));
    public static Closure EqualChar(Closure left, Closure right) => RuntimeValues.Int(RuntimeOps.Char(left) == RuntimeOps.Char(right) ? 1 : 0);
    public static Closure AddFloat(Closure left, Closure right) => RuntimeValues.Float(RuntimeOps.Float(left) + RuntimeOps.Float(right));
    public static Closure AddDouble(Closure left, Closure right) => RuntimeValues.Double(RuntimeOps.Double(left) + RuntimeOps.Double(right));
    public static Closure StateToken() => RuntimeValues.State();
}

public static class RuntimeIo
{
    public static Closure PrintLine(Closure value)
    {
        Console.WriteLine(value.Enter());
        return StateToken.Instance;
    }
}
