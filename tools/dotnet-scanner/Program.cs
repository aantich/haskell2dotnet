using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Text.Json;
using System.Text.Json.Serialization;

namespace DotNetScanner;

/// <summary>
/// Scans a .NET DLL via reflection and outputs JSON metadata for binding generation.
/// Usage: dotnet run -- /path/to/Assembly.dll [--namespace Prefix]
/// </summary>
class Program
{
    static int Main(string[] args)
    {
        if (args.Length < 1)
        {
            Console.Error.WriteLine("Usage: dotnet run -- <dll-path> [--namespace <prefix>]");
            return 1;
        }

        string dllPath = args[0];
        string? nsFilter = null;

        for (int i = 1; i < args.Length - 1; i++)
        {
            if (args[i] == "--namespace" && i + 1 < args.Length)
                nsFilter = args[++i];
        }

        if (!File.Exists(dllPath))
        {
            Console.Error.WriteLine($"File not found: {dllPath}");
            return 1;
        }

        try
        {
            // Load assembly in reflection-only context
            var assembly = Assembly.LoadFrom(dllPath);

            // Also load referenced assemblies so we can resolve base types
            var dir = Path.GetDirectoryName(dllPath) ?? ".";
            foreach (var refAsm in assembly.GetReferencedAssemblies())
            {
                try
                {
                    var refPath = Path.Combine(dir, refAsm.Name + ".dll");
                    if (File.Exists(refPath))
                        Assembly.LoadFrom(refPath);
                    else
                        Assembly.Load(refAsm);
                }
                catch { /* best effort */ }
            }

            var result = ScanAssembly(assembly, nsFilter);
            var options = new JsonSerializerOptions
            {
                WriteIndented = true,
                DefaultIgnoreCondition = JsonIgnoreCondition.WhenWritingNull,
                PropertyNamingPolicy = JsonNamingPolicy.CamelCase
            };
            Console.WriteLine(JsonSerializer.Serialize(result, options));
            return 0;
        }
        catch (Exception ex)
        {
            Console.Error.WriteLine($"Error scanning assembly: {ex.Message}");
            return 1;
        }
    }

    static AssemblyMetadata ScanAssembly(Assembly assembly, string? nsFilter)
    {
        var types = new List<TypeMetadata>();

        foreach (var type in assembly.GetExportedTypes())
        {
            // Filter: public, non-generic, non-nested, concrete classes
            if (!type.IsPublic) continue;
            if (type.IsGenericType) continue;
            if (type.IsNested) continue;
            if (!type.IsClass && !type.IsValueType) continue;
            if (type.IsEnum) continue;

            // Namespace filter
            if (nsFilter != null && !(type.Namespace?.StartsWith(nsFilter) ?? false))
                continue;

            // Skip compiler-generated types
            if (type.GetCustomAttributes(typeof(System.Runtime.CompilerServices.CompilerGeneratedAttribute), false).Length > 0)
                continue;

            // Skip obsolete types
            if (type.GetCustomAttributes(typeof(ObsoleteAttribute), false).Length > 0)
                continue;

            var meta = ScanType(type);
            if (meta != null)
                types.Add(meta);
        }

        return new AssemblyMetadata
        {
            Assembly = assembly.GetName().Name ?? "Unknown",
            Types = types
        };
    }

    static TypeMetadata? ScanType(Type type)
    {
        var constructors = new List<ConstructorMetadata>();
        foreach (var ctor in type.GetConstructors(BindingFlags.Public | BindingFlags.Instance))
        {
            var ps = ctor.GetParameters();
            if (ps.Length > 3) continue; // limit parameter count
            if (ps.Any(p => !IsSupportedType(p.ParameterType))) continue;

            constructors.Add(new ConstructorMetadata
            {
                Params = ps.Select(p => new ParamMetadata
                {
                    Name = p.Name ?? "arg" + p.Position,
                    Type = p.ParameterType.FullName ?? p.ParameterType.Name
                }).ToList()
            });
        }

        var properties = new List<PropertyMetadata>();
        foreach (var prop in type.GetProperties(BindingFlags.Public | BindingFlags.Instance | BindingFlags.DeclaredOnly))
        {
            if (prop.GetCustomAttributes(typeof(ObsoleteAttribute), false).Length > 0) continue;
            if (!IsSupportedType(prop.PropertyType)) continue;

            properties.Add(new PropertyMetadata
            {
                Name = prop.Name,
                Type = prop.PropertyType.FullName ?? prop.PropertyType.Name,
                CanRead = prop.CanRead && prop.GetGetMethod() != null,
                CanWrite = prop.CanWrite && prop.GetSetMethod() != null
            });
        }

        var methods = new List<MethodMetadata>();
        foreach (var method in type.GetMethods(BindingFlags.Public | BindingFlags.Instance | BindingFlags.DeclaredOnly))
        {
            if (method.IsSpecialName) continue; // skip property accessors, event add/remove
            if (method.GetCustomAttributes(typeof(ObsoleteAttribute), false).Length > 0) continue;
            if (method.IsGenericMethod) continue;

            var ps = method.GetParameters();
            if (ps.Length > 3) continue;
            if (ps.Any(p => !IsSupportedType(p.ParameterType))) continue;
            if (!IsSupportedType(method.ReturnType) && method.ReturnType != typeof(void)) continue;

            methods.Add(new MethodMetadata
            {
                Name = method.Name,
                ReturnType = method.ReturnType.FullName ?? method.ReturnType.Name,
                Params = ps.Select(p => new ParamMetadata
                {
                    Name = p.Name ?? "arg" + p.Position,
                    Type = p.ParameterType.FullName ?? p.ParameterType.Name
                }).ToList(),
                IsVirtual = method.IsVirtual,
                IsStatic = method.IsStatic
            });
        }

        // Static methods (0-1 args)
        foreach (var method in type.GetMethods(BindingFlags.Public | BindingFlags.Static | BindingFlags.DeclaredOnly))
        {
            if (method.IsSpecialName) continue;
            if (method.GetCustomAttributes(typeof(ObsoleteAttribute), false).Length > 0) continue;
            if (method.IsGenericMethod) continue;

            var ps = method.GetParameters();
            if (ps.Length > 3) continue;
            if (ps.Any(p => !IsSupportedType(p.ParameterType))) continue;
            if (!IsSupportedType(method.ReturnType) && method.ReturnType != typeof(void)) continue;

            methods.Add(new MethodMetadata
            {
                Name = method.Name,
                ReturnType = method.ReturnType.FullName ?? method.ReturnType.Name,
                Params = ps.Select(p => new ParamMetadata
                {
                    Name = p.Name ?? "arg" + p.Position,
                    Type = p.ParameterType.FullName ?? p.ParameterType.Name
                }).ToList(),
                IsVirtual = false,
                IsStatic = true
            });
        }

        var events = new List<EventMetadata>();
        foreach (var evt in type.GetEvents(BindingFlags.Public | BindingFlags.Instance | BindingFlags.DeclaredOnly))
        {
            if (evt.GetCustomAttributes(typeof(ObsoleteAttribute), false).Length > 0) continue;

            events.Add(new EventMetadata
            {
                Name = evt.Name,
                HandlerType = evt.EventHandlerType?.FullName ?? "System.EventHandler"
            });
        }

        // Build hierarchy
        var hierarchy = new List<string>();
        var baseType = type.BaseType;
        while (baseType != null && baseType != typeof(object))
        {
            hierarchy.Add(baseType.FullName ?? baseType.Name);
            baseType = baseType.BaseType;
        }
        hierarchy.Add("System.Object");

        // Build interfaces
        var interfaces = type.GetInterfaces()
            .Where(i => i.IsPublic && !i.IsGenericType)
            .Select(i => i.FullName ?? i.Name)
            .ToList();

        return new TypeMetadata
        {
            FullName = type.FullName ?? type.Name,
            Namespace = type.Namespace ?? "",
            Name = type.Name,
            BaseType = type.BaseType?.FullName,
            IsAbstract = type.IsAbstract,
            IsSealed = type.IsSealed,
            IsPublic = type.IsPublic,
            Constructors = constructors,
            Properties = properties,
            Methods = methods,
            Events = events,
            Interfaces = interfaces,
            Hierarchy = hierarchy
        };
    }

    /// <summary>
    /// Check if a .NET type is supported for binding generation.
    /// Supports: primitives, string, object, void, and non-generic public classes.
    /// </summary>
    static bool IsSupportedType(Type t)
    {
        if (t == typeof(void)) return true;
        if (t == typeof(string)) return true;
        if (t == typeof(int) || t == typeof(long)) return true;
        if (t == typeof(bool)) return true;
        if (t == typeof(double) || t == typeof(float)) return true;
        if (t == typeof(object)) return true;
        if (t == typeof(char)) return true;
        // Non-generic public class/struct
        if ((t.IsClass || t.IsValueType) && t.IsPublic && !t.IsGenericType)
            return true;
        return false;
    }
}

// JSON output types

class AssemblyMetadata
{
    public string Assembly { get; set; } = "";
    public List<TypeMetadata> Types { get; set; } = new();
}

class TypeMetadata
{
    public string FullName { get; set; } = "";
    public string Namespace { get; set; } = "";
    public string Name { get; set; } = "";
    public string? BaseType { get; set; }
    public bool IsAbstract { get; set; }
    public bool IsSealed { get; set; }
    public bool IsPublic { get; set; }
    public List<ConstructorMetadata> Constructors { get; set; } = new();
    public List<PropertyMetadata> Properties { get; set; } = new();
    public List<MethodMetadata> Methods { get; set; } = new();
    public List<EventMetadata> Events { get; set; } = new();
    public List<string> Interfaces { get; set; } = new();
    public List<string> Hierarchy { get; set; } = new();
}

class ConstructorMetadata
{
    public List<ParamMetadata> Params { get; set; } = new();
}

class PropertyMetadata
{
    public string Name { get; set; } = "";
    public string Type { get; set; } = "";
    public bool CanRead { get; set; }
    public bool CanWrite { get; set; }
}

class MethodMetadata
{
    public string Name { get; set; } = "";
    public string ReturnType { get; set; } = "";
    public List<ParamMetadata> Params { get; set; } = new();
    public bool IsVirtual { get; set; }
    public bool IsStatic { get; set; }
}

class EventMetadata
{
    public string Name { get; set; } = "";
    public string HandlerType { get; set; } = "";
}

class ParamMetadata
{
    public string Name { get; set; } = "";
    public string Type { get; set; } = "";
}
