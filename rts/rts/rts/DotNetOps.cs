using System;
using System.Collections;
using System.Linq;
using System.Reflection;
using Avalonia;
using Avalonia.Controls;
using Avalonia.Themes.Simple;

namespace SuperstringSolutions.HSNet.STG
{
    /// <summary>
    /// .NET interop operations — reflection-based dispatch for Haskell→.NET calls.
    /// All methods follow the IO primop pattern: return UNBOXED_TUPLE([result])
    /// (void-rep State# is stripped by GHC CodeGen).
    /// Uses TypeCache for cached reflection lookups on hot paths.
    /// </summary>
    public static class DOTNET
    {
        /// <summary>
        /// Enable verbose logging for .NET interop debugging.
        /// Set to true to see detailed reflection info on stderr.
        /// </summary>
        public static bool Debug = false;

        private static void DebugLog(string msg)
        {
            if (Debug) Console.Error.WriteLine("[DOTNET] " + msg);
        }

        /// <summary>
        /// Helper called by dynamically-compiled event handler delegates.
        /// </summary>
        private static void InvokeEventHandler(CLOSURE handler, object args)
        {
            CLOSURE evtRef = new DOTNET_REF(args);
            CLOSURE ioAction = STG.APPLY(handler.ENTER, new CLOSURE[] { evtRef });
            STG.APPLY(ioAction, new CLOSURE[] { STATE_TOKEN.Instance });
        }

        /// <summary>
        /// dotnetNew: create a new .NET object by class name.
        /// Args: className (CLOSURE [Char]), state (CLOSURE)
        /// </summary>
        public static CLOSURE New(CLOSURE className, CLOSURE state)
        {
            string name = Marshal.HaskellListToString(className);
            DebugLog("New: resolving type '" + name + "'");
            Type type = TypeCache.ResolveType(name);
            object instance_ = Activator.CreateInstance(type);
            DebugLog("New: created " + type.FullName);
            return new UNBOXED_TUPLE(new CLOSURE[] { new DOTNET_REF(instance_) });
        }

        /// <summary>
        /// dotnetGet: get a property value from a .NET object.
        /// Args: target (DOTNET_REF), propName ([Char]), state
        /// </summary>
        public static CLOSURE GetProp(CLOSURE target, CLOSURE propName, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string prop = Marshal.HaskellListToString(propName);
            DebugLog("GetProp: " + obj.GetType().Name + "." + prop);
            PropertyInfo pi = TypeCache.GetProperty(obj.GetType(), prop);
            object val = pi.GetValue(obj);
            return new UNBOXED_TUPLE(new CLOSURE[] { Marshal.ToHaskell(val) });
        }

        /// <summary>
        /// dotnetSet: set a property on a .NET object from a DOTNET_REF value.
        /// Args: target, propName, value (DOTNET_REF), state
        /// </summary>
        public static CLOSURE SetProp(CLOSURE target, CLOSURE propName, CLOSURE value, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string prop = Marshal.HaskellListToString(propName);
            object val = Marshal.FromHaskell(value);
            DebugLog("SetProp: " + obj.GetType().Name + "." + prop + " = " + val);
            PropertyInfo pi = TypeCache.GetProperty(obj.GetType(), prop);
            pi.SetValue(obj, val);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        /// <summary>
        /// dotnetSetStr: set a property from a Haskell string value.
        /// Args: target, propName, strValue ([Char]), state
        /// </summary>
        public static CLOSURE SetPropStr(CLOSURE target, CLOSURE propName, CLOSURE strValue, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string prop = Marshal.HaskellListToString(propName);
            string val = Marshal.HaskellListToString(strValue);
            DebugLog("SetPropStr: " + obj.GetType().Name + "." + prop + " = \"" + val + "\"");
            PropertyInfo pi = TypeCache.GetProperty(obj.GetType(), prop);
            pi.SetValue(obj, val);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        /// <summary>
        /// dotnetCall: call a 0-arg instance method.
        /// Args: target, methodName ([Char]), state
        /// </summary>
        public static CLOSURE Call(CLOSURE target, CLOSURE methodName, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string method = Marshal.HaskellListToString(methodName);
            DebugLog("Call: " + obj.GetType().Name + "." + method + "()");
            object result = TypeCache.InvokeMethod(obj, method, Array.Empty<object>());
            return new UNBOXED_TUPLE(new CLOSURE[] { Marshal.ToHaskell(result) });
        }

        /// <summary>
        /// dotnetCallStr: call an instance method with one string argument.
        /// Args: target, methodName ([Char]), strArg ([Char]), state
        /// </summary>
        public static CLOSURE CallStr(CLOSURE target, CLOSURE methodName, CLOSURE strArg, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string method = Marshal.HaskellListToString(methodName);
            string arg = Marshal.HaskellListToString(strArg);
            DebugLog("CallStr: " + obj.GetType().Name + "." + method + "(\"" + arg + "\")");
            object result = TypeCache.InvokeMethod(obj, method, new object[] { arg });
            return new UNBOXED_TUPLE(new CLOSURE[] { Marshal.ToHaskell(result) });
        }

        /// <summary>
        /// dotnetToString: call .ToString() on a .NET object, return as [Char].
        /// Args: target, state
        /// </summary>
        public static CLOSURE ToString(CLOSURE target, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string str = obj?.ToString() ?? "null";
            DebugLog("ToString: " + obj?.GetType().Name + " → \"" + str + "\"");
            return new UNBOXED_TUPLE(new CLOSURE[] { Marshal.StringToHaskellList(str) });
        }

        /// <summary>
        /// dotnetOn: subscribe to an event with a Haskell handler.
        /// Args: target, eventName ([Char]), handler (FUN), state
        /// The handler is a FUN that takes (Ref evt -> IO ()).
        /// </summary>
        public static CLOSURE Subscribe(CLOSURE target, CLOSURE eventName, CLOSURE handler, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string evtName = Marshal.HaskellListToString(eventName);
            DebugLog("Subscribe: " + obj.GetType().Name + "." + evtName);
            EventInfo ei = TypeCache.GetEvent(obj.GetType(), evtName);

            // Build a properly-typed delegate dynamically using System.Linq.Expressions.
            // This handles EventHandler, EventHandler<T>, and any custom delegate with (sender, args).
            Type handlerType = ei.EventHandlerType;
            MethodInfo invokeMethod = handlerType.GetMethod("Invoke");
            var paramInfos = invokeMethod.GetParameters();
            DebugLog("Subscribe: delegate type = " + handlerType.FullName +
                     ", params = (" + string.Join(", ", paramInfos.Select(p => p.ParameterType.Name + " " + p.Name)) + ")");

            var parameters = paramInfos.Select(p =>
                System.Linq.Expressions.Expression.Parameter(p.ParameterType, p.Name)).ToArray();

            // The body calls our static helper with the Haskell handler closure and the event args
            var callExpr = System.Linq.Expressions.Expression.Call(
                typeof(DOTNET).GetMethod("InvokeEventHandler", BindingFlags.NonPublic | BindingFlags.Static),
                System.Linq.Expressions.Expression.Constant(handler),
                System.Linq.Expressions.Expression.Convert(parameters.Length > 1 ? parameters[1] : parameters[0],
                    typeof(object)));
            var lambda = System.Linq.Expressions.Expression.Lambda(handlerType, callExpr, parameters);
            Delegate del = lambda.Compile();
            ei.AddEventHandler(obj, del);

            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        /// <summary>
        /// dotnetSetInt: set a numeric property on a .NET object.
        /// Args: target, propName ([Char]), intValue (CONPRIM&lt;int&gt;), state
        /// </summary>
        public static CLOSURE SetPropInt(CLOSURE target, CLOSURE propName, CLOSURE intValue, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string prop = Marshal.HaskellListToString(propName);
            int val = ((CONPRIM<int>)intValue.ENTER).Val;
            PropertyInfo pi = TypeCache.GetProperty(obj.GetType(), prop);
            DebugLog("SetPropInt: " + obj.GetType().Name + "." + prop + " = " + val +
                     " (property type: " + pi.PropertyType.Name + ")");
            // Convert int to the actual property type (double for Width/Height etc.)
            object converted = Convert.ChangeType(val, pi.PropertyType);
            pi.SetValue(obj, converted);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        /// <summary>
        /// dotnetAddChild: add a child control to a container.
        /// Uses cached reflection to access .Children property and call .Add()
        /// Args: parent (DOTNET_REF), child (DOTNET_REF), state
        /// </summary>
        public static CLOSURE AddChild(CLOSURE parent, CLOSURE child, CLOSURE state)
        {
            object parentObj = ((DOTNET_REF)parent.ENTER).Value;
            object childObj = ((DOTNET_REF)child.ENTER).Value;
            DebugLog("AddChild: " + parentObj.GetType().Name + " ← " + childObj.GetType().Name);
            // Get Children property
            PropertyInfo childrenProp = TypeCache.GetProperty(parentObj.GetType(), "Children");
            object children = childrenProp.GetValue(parentObj);
            // Call Add method on the children collection
            TypeCache.InvokeMethod(children, "Add", new object[] { childObj });
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        /// <summary>
        /// dotnetRunAvalonia: start an Avalonia application and call a Haskell callback
        /// with the Application instance.
        /// Args: callback (FUN: Ref app -> IO ()), state
        /// </summary>
        public static CLOSURE RunAvalonia(CLOSURE callback, CLOSURE state)
        {
            DebugLog("RunAvalonia: starting Avalonia app");
            AppBuilder.Configure<Application>()
                .UsePlatformDetect()
                .Start((app, args) =>
                {
                    app.Styles.Add(new SimpleTheme());
                    app.RequestedThemeVariant = Avalonia.Styling.ThemeVariant.Default;
                    // Call Haskell callback with the app reference
                    var appRef = new DOTNET_REF(app);
                    CLOSURE ioAction = STG.APPLY(callback.ENTER, new CLOSURE[] { appRef });
                    STG.APPLY(ioAction, new CLOSURE[] { STATE_TOKEN.Instance });
                }, Array.Empty<string>());
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        /// <summary>
        /// dotnetSetOverride: set a CLOSURE field on a proxy object (for virtual method overrides).
        /// Args: target (DOTNET_REF of proxy), fieldName ([Char]), handler (FUN/CLOSURE), state
        /// </summary>
        public static CLOSURE SetOverride(CLOSURE target, CLOSURE fieldName, CLOSURE handler, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string field = Marshal.HaskellListToString(fieldName);
            DebugLog("SetOverride: " + obj.GetType().Name + "." + field);
            FieldInfo fi = obj.GetType().GetField(field, BindingFlags.Public | BindingFlags.Instance);
            if (fi == null)
                throw new Exception("DOTNET.SetOverride: field '" + field + "' not found on " + obj.GetType().FullName);
            fi.SetValue(obj, handler);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        /// <summary>
        /// dotnetCallBase: call the base implementation of a virtual method on a proxy.
        /// Calls the Base_{methodName} helper generated on the proxy class.
        /// Args: target (DOTNET_REF of proxy), methodName ([Char]), state
        /// </summary>
        public static CLOSURE CallBase(CLOSURE target, CLOSURE methodName, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string method = "Base_" + Marshal.HaskellListToString(methodName);
            DebugLog("CallBase: " + obj.GetType().Name + "." + method + "()");
            TypeCache.InvokeMethod(obj, method, Array.Empty<object>());
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        // ============================================================
        // Binding generator methods: multi-arg calls, typed getters, static calls
        // ============================================================

        /// <summary>
        /// dotnetCallRef: invoke method with one Ref argument.
        /// Args: target, methodName ([Char]), arg (DOTNET_REF), state
        /// </summary>
        public static CLOSURE CallRef(CLOSURE target, CLOSURE methodName, CLOSURE arg, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string method = Marshal.HaskellListToString(methodName);
            object argVal = ((DOTNET_REF)arg.ENTER).Value;
            DebugLog("CallRef: " + obj.GetType().Name + "." + method + "(" + argVal + ")");
            object result = TypeCache.InvokeMethod(obj, method, new object[] { argVal });
            CLOSURE wrapped = result != null ? new DOTNET_REF(result) : new CON(1, CLOSURE.EMPTY);
            return new UNBOXED_TUPLE(new CLOSURE[] { wrapped });
        }

        /// <summary>
        /// dotnetCallInt: invoke method with one int argument.
        /// Args: target, methodName ([Char]), intArg (boxed Int), state
        /// </summary>
        public static CLOSURE CallInt(CLOSURE target, CLOSURE methodName, CLOSURE intArg, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string method = Marshal.HaskellListToString(methodName);
            int val = Marshal.HaskellIntToInt(intArg);
            DebugLog("CallInt: " + obj.GetType().Name + "." + method + "(" + val + ")");
            object result = TypeCache.InvokeMethod(obj, method, new object[] { val });
            CLOSURE wrapped = result != null ? new DOTNET_REF(result) : new CON(1, CLOSURE.EMPTY);
            return new UNBOXED_TUPLE(new CLOSURE[] { wrapped });
        }

        /// <summary>
        /// dotnetCallArgs: invoke method with two Ref arguments.
        /// Args: target, methodName ([Char]), arg1, arg2, state
        /// </summary>
        public static CLOSURE CallArgs(CLOSURE target, CLOSURE methodName, CLOSURE arg1, CLOSURE arg2, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string method = Marshal.HaskellListToString(methodName);
            object a1 = ((DOTNET_REF)arg1.ENTER).Value;
            object a2 = ((DOTNET_REF)arg2.ENTER).Value;
            DebugLog("CallArgs: " + obj.GetType().Name + "." + method + "(" + a1 + ", " + a2 + ")");
            object result = TypeCache.InvokeMethod(obj, method, new object[] { a1, a2 });
            CLOSURE wrapped = result != null ? new DOTNET_REF(result) : new CON(1, CLOSURE.EMPTY);
            return new UNBOXED_TUPLE(new CLOSURE[] { wrapped });
        }

        /// <summary>
        /// dotnetGetStr: get property value as Haskell [Char].
        /// Args: target, propName ([Char]), state
        /// </summary>
        public static CLOSURE GetPropStr(CLOSURE target, CLOSURE propName, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string prop = Marshal.HaskellListToString(propName);
            DebugLog("GetPropStr: " + obj.GetType().Name + "." + prop);
            var pi = TypeCache.GetProperty(obj.GetType(), prop);
            object val = pi.GetValue(obj);
            string str = val?.ToString() ?? "";
            return new UNBOXED_TUPLE(new CLOSURE[] { Marshal.StringToHaskellList(str) });
        }

        /// <summary>
        /// dotnetGetInt: get property value as Haskell Int.
        /// Args: target, propName ([Char]), state
        /// </summary>
        public static CLOSURE GetPropInt(CLOSURE target, CLOSURE propName, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string prop = Marshal.HaskellListToString(propName);
            DebugLog("GetPropInt: " + obj.GetType().Name + "." + prop);
            var pi = TypeCache.GetProperty(obj.GetType(), prop);
            object val = pi.GetValue(obj);
            int intVal = Convert.ToInt32(val);
            return new UNBOXED_TUPLE(new CLOSURE[] { Marshal.IntToHaskellInt(intVal) });
        }

        /// <summary>
        /// dotnetGetBool: get property value as Haskell Bool.
        /// Args: target, propName ([Char]), state
        /// </summary>
        public static CLOSURE GetPropBool(CLOSURE target, CLOSURE propName, CLOSURE state)
        {
            object obj = ((DOTNET_REF)target.ENTER).Value;
            string prop = Marshal.HaskellListToString(propName);
            DebugLog("GetPropBool: " + obj.GetType().Name + "." + prop);
            var pi = TypeCache.GetProperty(obj.GetType(), prop);
            object val = pi.GetValue(obj);
            bool boolVal = Convert.ToBoolean(val);
            // True = CON tag 2, False = CON tag 1 (matching GHC's Bool encoding)
            return new UNBOXED_TUPLE(new CLOSURE[] { boolVal ? new CON(2, CLOSURE.EMPTY) : new CON(1, CLOSURE.EMPTY) });
        }

        /// <summary>
        /// dotnetNewStr: create .NET object with one string constructor arg.
        /// Args: className ([Char]), strArg ([Char]), state
        /// </summary>
        public static CLOSURE NewStr(CLOSURE className, CLOSURE strArg, CLOSURE state)
        {
            string clsName = Marshal.HaskellListToString(className);
            string arg = Marshal.HaskellListToString(strArg);
            DebugLog("NewStr: new " + clsName + "(\"" + arg + "\")");
            Type type = TypeCache.ResolveType(clsName);
            object obj = Activator.CreateInstance(type, new object[] { arg });
            return new UNBOXED_TUPLE(new CLOSURE[] { new DOTNET_REF(obj) });
        }

        /// <summary>
        /// dotnetCallStatic: call static 0-arg method on a class.
        /// Args: className ([Char]), methodName ([Char]), state
        /// </summary>
        public static CLOSURE CallStatic(CLOSURE className, CLOSURE methodName, CLOSURE state)
        {
            string clsName = Marshal.HaskellListToString(className);
            string method = Marshal.HaskellListToString(methodName);
            DebugLog("CallStatic: " + clsName + "." + method + "()");
            Type type = TypeCache.ResolveType(clsName);
            object result = type.InvokeMember(method,
                System.Reflection.BindingFlags.InvokeMethod | System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.Public,
                null, null, Array.Empty<object>());
            CLOSURE wrapped = result != null ? new DOTNET_REF(result) : new CON(1, CLOSURE.EMPTY);
            return new UNBOXED_TUPLE(new CLOSURE[] { wrapped });
        }

        /// <summary>
        /// dotnetCallStaticStr: call static method with one string arg.
        /// Args: className ([Char]), methodName ([Char]), strArg ([Char]), state
        /// </summary>
        public static CLOSURE CallStaticStr(CLOSURE className, CLOSURE methodName, CLOSURE strArg, CLOSURE state)
        {
            string clsName = Marshal.HaskellListToString(className);
            string method = Marshal.HaskellListToString(methodName);
            string arg = Marshal.HaskellListToString(strArg);
            DebugLog("CallStaticStr: " + clsName + "." + method + "(\"" + arg + "\")");
            Type type = TypeCache.ResolveType(clsName);
            object result = type.InvokeMember(method,
                System.Reflection.BindingFlags.InvokeMethod | System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.Public,
                null, null, new object[] { arg });
            CLOSURE wrapped = result != null ? new DOTNET_REF(result) : new CON(1, CLOSURE.EMPTY);
            return new UNBOXED_TUPLE(new CLOSURE[] { wrapped });
        }

        /// <summary>
        /// dotnetRunApp: run the Avalonia main loop with a window.
        /// Calls Application.Run(window) equivalent via Avalonia desktop lifetime.
        /// Args: app (DOTNET_REF of Application), window (DOTNET_REF of Window), state
        /// </summary>
        public static CLOSURE RunApp(CLOSURE appRef, CLOSURE windowRef, CLOSURE state)
        {
            object appObj = ((DOTNET_REF)appRef.ENTER).Value;
            object winObj = ((DOTNET_REF)windowRef.ENTER).Value;
            DebugLog("RunApp: app=" + appObj.GetType().Name + ", window=" + winObj.GetType().Name);
            if (appObj is Application app && winObj is Window win)
            {
                win.Show();
                app.Run(win);
            }
            else
            {
                throw new Exception("DOTNET.RunApp: expected Application and Window arguments, got " +
                    appObj.GetType().FullName + " and " + winObj.GetType().FullName);
            }
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }
    }
}
