using System;
using System.Collections.Concurrent;
using System.Reflection;

namespace SuperstringSolutions.HSNet.STG
{
    /// <summary>
    /// Caches resolved Types, PropertyInfo, MethodInfo, and EventInfo for .NET interop.
    /// Avoids repeated reflection lookups on hot paths (event handlers, loops).
    /// Thread-safe via ConcurrentDictionary.
    /// </summary>
    public static class TypeCache
    {
        private static readonly ConcurrentDictionary<string, Type> _types = new();
        private static readonly ConcurrentDictionary<(Type, string), PropertyInfo> _props = new();
        private static readonly ConcurrentDictionary<(Type, string, int), MethodInfo> _methods = new();
        private static readonly ConcurrentDictionary<(Type, string), EventInfo> _events = new();

        /// <summary>
        /// Resolve a .NET type by name, with caching.
        /// Falls back to scanning loaded assemblies if Type.GetType() fails.
        /// </summary>
        public static Type ResolveType(string typeName)
        {
            return _types.GetOrAdd(typeName, name =>
            {
                // Try direct resolution first
                Type t = Type.GetType(name);
                if (t != null) return t;

                // Scan loaded assemblies
                foreach (var asm in AppDomain.CurrentDomain.GetAssemblies())
                {
                    t = asm.GetType(name);
                    if (t != null) return t;
                }

                throw new Exception(
                    "TypeCache.ResolveType: cannot find type '" + name + "'. " +
                    "Loaded assemblies: " + string.Join(", ",
                        Array.ConvertAll(AppDomain.CurrentDomain.GetAssemblies(), a => a.GetName().Name)));
            });
        }

        /// <summary>
        /// Get a public instance property by name, with caching.
        /// </summary>
        public static PropertyInfo GetProperty(Type type, string propName)
        {
            return _props.GetOrAdd((type, propName), key =>
            {
                PropertyInfo pi = key.Item1.GetProperty(key.Item2,
                    BindingFlags.Public | BindingFlags.Instance);
                if (pi == null)
                    throw new Exception(
                        "TypeCache.GetProperty: no property '" + key.Item2 + "' on " + key.Item1.FullName +
                        ". Available properties: " + string.Join(", ",
                            Array.ConvertAll(key.Item1.GetProperties(BindingFlags.Public | BindingFlags.Instance),
                                p => p.Name)));
                return pi;
            });
        }

        /// <summary>
        /// Get a public instance event by name, with caching.
        /// </summary>
        public static EventInfo GetEvent(Type type, string eventName)
        {
            return _events.GetOrAdd((type, eventName), key =>
            {
                EventInfo ei = key.Item1.GetEvent(key.Item2);
                if (ei == null)
                    throw new Exception(
                        "TypeCache.GetEvent: no event '" + key.Item2 + "' on " + key.Item1.FullName +
                        ". Available events: " + string.Join(", ",
                            Array.ConvertAll(key.Item1.GetEvents(), e => e.Name)));
                return ei;
            });
        }

        /// <summary>
        /// Invoke a public instance method by name with the given arguments.
        /// Uses cached MethodInfo when possible (keyed by type + name + arg count).
        /// </summary>
        public static object InvokeMethod(object obj, string methodName, object[] args)
        {
            var type = obj.GetType();
            int argCount = args.Length;
            var mi = _methods.GetOrAdd((type, methodName, argCount), key =>
            {
                // Find matching method by name and parameter count
                var methods = key.Item1.GetMethods(BindingFlags.Public | BindingFlags.Instance);
                foreach (var m in methods)
                {
                    if (m.Name == key.Item2 && m.GetParameters().Length == key.Item3)
                        return m;
                }
                throw new Exception(
                    "TypeCache.InvokeMethod: no method '" + key.Item2 + "' with " + key.Item3 +
                    " arg(s) on " + key.Item1.FullName +
                    ". Available methods: " + string.Join(", ",
                        Array.ConvertAll(
                            Array.FindAll(methods, m => m.DeclaringType != typeof(object)),
                            m => m.Name + "(" + m.GetParameters().Length + ")")));
            });
            return mi.Invoke(obj, args);
        }
    }
}
