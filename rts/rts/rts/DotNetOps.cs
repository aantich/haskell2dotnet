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
    /// </summary>
    public static class DOTNET
    {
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
        /// Resolve a .NET type by name, scanning loaded assemblies as fallback.
        /// </summary>
        private static Type ResolveType(string typeName)
        {
            // Try direct resolution first
            Type t = Type.GetType(typeName);
            if (t != null) return t;

            // Scan loaded assemblies
            foreach (var asm in AppDomain.CurrentDomain.GetAssemblies())
            {
                t = asm.GetType(typeName);
                if (t != null) return t;
            }

            throw new Exception("DOTNET.ResolveType: cannot find type '" + typeName + "'");
        }

        /// <summary>
        /// dotnetNew: create a new .NET object by class name.
        /// Args: className (CLOSURE [Char]), state (CLOSURE)
        /// </summary>
        public static CLOSURE New(CLOSURE className, CLOSURE state)
        {
            string name = Marshal.HaskellListToString(className);
            Type type = ResolveType(name);
            object instance_ = Activator.CreateInstance(type);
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
            PropertyInfo pi = obj.GetType().GetProperty(prop,
                BindingFlags.Public | BindingFlags.Instance);
            if (pi == null)
                throw new Exception("DOTNET.GetProp: no property '" + prop + "' on " + obj.GetType().Name);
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
            PropertyInfo pi = obj.GetType().GetProperty(prop,
                BindingFlags.Public | BindingFlags.Instance);
            if (pi == null)
                throw new Exception("DOTNET.SetProp: no property '" + prop + "' on " + obj.GetType().Name);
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
            PropertyInfo pi = obj.GetType().GetProperty(prop,
                BindingFlags.Public | BindingFlags.Instance);
            if (pi == null)
                throw new Exception("DOTNET.SetPropStr: no property '" + prop + "' on " + obj.GetType().Name);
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
            object result = obj.GetType().InvokeMember(method,
                BindingFlags.Public | BindingFlags.Instance | BindingFlags.InvokeMethod,
                null, obj, Array.Empty<object>());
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
            object result = obj.GetType().InvokeMember(method,
                BindingFlags.Public | BindingFlags.Instance | BindingFlags.InvokeMethod,
                null, obj, new object[] { arg });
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
            EventInfo ei = obj.GetType().GetEvent(evtName);
            if (ei == null)
                throw new Exception("DOTNET.Subscribe: no event '" + evtName + "' on " + obj.GetType().Name);

            // Build a properly-typed delegate dynamically using System.Linq.Expressions.
            // This handles EventHandler, EventHandler<T>, and any custom delegate with (sender, args).
            Type handlerType = ei.EventHandlerType;
            MethodInfo invokeMethod = handlerType.GetMethod("Invoke");
            var paramInfos = invokeMethod.GetParameters();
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
            PropertyInfo pi = obj.GetType().GetProperty(prop,
                BindingFlags.Public | BindingFlags.Instance);
            if (pi == null)
                throw new Exception("DOTNET.SetPropInt: no property '" + prop + "' on " + obj.GetType().Name);
            // Convert int to the actual property type (double for Width/Height etc.)
            object converted = Convert.ChangeType(val, pi.PropertyType);
            pi.SetValue(obj, converted);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        /// <summary>
        /// dotnetAddChild: add a child control to a container.
        /// Uses reflection to access .Children property and call .Add()
        /// Args: parent (DOTNET_REF), child (DOTNET_REF), state
        /// </summary>
        public static CLOSURE AddChild(CLOSURE parent, CLOSURE child, CLOSURE state)
        {
            object parentObj = ((DOTNET_REF)parent.ENTER).Value;
            object childObj = ((DOTNET_REF)child.ENTER).Value;
            // Get Children property
            PropertyInfo childrenProp = parentObj.GetType().GetProperty("Children",
                BindingFlags.Public | BindingFlags.Instance);
            if (childrenProp == null)
                throw new Exception("DOTNET.AddChild: no Children property on " + parentObj.GetType().Name);
            object children = childrenProp.GetValue(parentObj);
            // Call Add method on the children collection
            children.GetType().InvokeMember("Add",
                BindingFlags.Public | BindingFlags.Instance | BindingFlags.InvokeMethod,
                null, children, new object[] { childObj });
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        /// <summary>
        /// dotnetRunAvalonia: start an Avalonia application and call a Haskell callback
        /// with the Application instance.
        /// Args: callback (FUN: Ref app -> IO ()), state
        /// </summary>
        public static CLOSURE RunAvalonia(CLOSURE callback, CLOSURE state)
        {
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
        /// dotnetRunApp: run the Avalonia main loop with a window.
        /// Calls Application.Run(window) equivalent via Avalonia desktop lifetime.
        /// Args: app (DOTNET_REF of Application), window (DOTNET_REF of Window), state
        /// </summary>
        public static CLOSURE RunApp(CLOSURE appRef, CLOSURE windowRef, CLOSURE state)
        {
            object appObj = ((DOTNET_REF)appRef.ENTER).Value;
            object winObj = ((DOTNET_REF)windowRef.ENTER).Value;
            if (appObj is Application app && winObj is Window win)
            {
                win.Show();
                app.Run(win);
            }
            else
            {
                throw new Exception("DOTNET.RunApp: expected Application and Window arguments");
            }
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }
    }
}
