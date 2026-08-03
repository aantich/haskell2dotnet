using HsNet.Runtime;

Closure Int(long value) => RuntimeValues.Int(value);
long Unbox(Closure value) => RuntimeOps.Int(value);
Closure[] Args(params Closure[] values) => values;
void Equal(long expected, Closure actual, string label)
{
    if (Unbox(actual) != expected) throw new InvalidOperationException($"{label}: expected {expected}, got {Unbox(actual)}");
}

EntryCode addCode = (_, arguments) => RuntimePrimOps.AddInt(arguments[0], arguments[1]);
Closure add = RuntimeFactory.Function(2, RuntimeOps.EmptyArguments, addCode);
Equal(42, RuntimeOps.Apply(add, Args(Int(20), Int(22))), "exact application");
Closure partial = RuntimeOps.Apply(add, Args(Int(20)));
Equal(42, RuntimeOps.Apply(partial, Args(Int(22))), "partial application");

EntryCode capturedCode = (freeVariables, arguments) => RuntimePrimOps.AddInt(freeVariables[0], arguments[0]);
Closure captured = RuntimeFactory.Function(1, Args(Int(20)), capturedCode);
Equal(42, RuntimeOps.Apply(captured, Args(Int(22))), "captured free variable");

EntryCode returnAddCode = (_, _) => add;
Closure returnAdd = RuntimeFactory.Function(1, RuntimeOps.EmptyArguments, returnAddCode);
Equal(42, RuntimeOps.Apply(returnAdd, Args(Int(0), Int(20), Int(22))), "over application");

int evaluations = 0;
EntryCode thunkCode = (_, _) => { evaluations++; return Int(21); };
Closure thunk = RuntimeFactory.Thunk(RuntimeOps.EmptyArguments, thunkCode);
Equal(42, RuntimePrimOps.AddInt(thunk, thunk), "shared thunk");
if (evaluations != 1 || RuntimeOps.ThunkEvaluationCount(thunk) != 1)
    throw new InvalidOperationException("thunk did not update after one evaluation");

Closure left = RuntimeFactory.Indirection();
Closure right = RuntimeFactory.Indirection();
Closure leftNode = RuntimeFactory.Constructor(1, Args(Int(1), right));
Closure rightNode = RuntimeFactory.Constructor(2, Args(Int(2), left));
RuntimeFactory.Backpatch(left, leftNode);
RuntimeFactory.Backpatch(right, rightNode);
if (RuntimeOps.ConstructorTag(left) != 1 || RuntimeOps.ConstructorTag(RuntimeOps.ConstructorField(left, 1)) != 2)
    throw new InvalidOperationException("recursive indirection graph was not backpatched");

if (RuntimeOps.Word(RuntimePrimOps.AddWord(RuntimeValues.Word(1), RuntimeValues.Word(2))) != 3)
    throw new InvalidOperationException("word primitive failed");
Equal(1, RuntimePrimOps.EqualChar(RuntimeValues.Char('x'), RuntimeValues.Char('x')), "char primitive");
if (Math.Abs(RuntimeOps.Float(RuntimePrimOps.AddFloat(RuntimeValues.Float(1.25f), RuntimeValues.Float(2.5f))) - 3.75f) > 0.0001f)
    throw new InvalidOperationException("float primitive failed");
if (Math.Abs(RuntimeOps.Double(RuntimePrimOps.AddDouble(RuntimeValues.Double(1.25), RuntimeValues.Double(2.5))) - 3.75) > 0.0001)
    throw new InvalidOperationException("double primitive failed");
if (!ReferenceEquals(RuntimePrimOps.StateToken(), StateToken.Instance))
    throw new InvalidOperationException("state token transport failed");

Closure tuple = RuntimeFactory.UnboxedTuple(Args(Int(1), Int(2)));
if (tuple is not UnboxedTupleValue unboxed || unboxed.Fields.Length != 2)
    throw new InvalidOperationException("unboxed tuple transport failed");

Console.WriteLine("runtime contract tests passed");
