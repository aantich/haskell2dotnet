#!/usr/bin/env node
// scan.js — TypeScript .d.ts → JSON metadata scanner
// Usage: node scan.js <file.d.ts> [--filter "Pattern*"] [--namespace "DOM"]
//
// Outputs JSON compatible with the .NET scanner schema so gen-bindings can consume it.

import ts from 'typescript';
import { readFileSync } from 'node:fs';
import { basename } from 'node:path';

// ============================================================
// CLI argument parsing
// ============================================================
const args = process.argv.slice(2);
let inputFile = null;
let filterPattern = null;
let namespace = null;

for (let i = 0; i < args.length; i++) {
    if (args[i] === '--filter' && i + 1 < args.length) {
        filterPattern = args[++i];
    } else if (args[i] === '--namespace' && i + 1 < args.length) {
        namespace = args[++i];
    } else if (!args[i].startsWith('--')) {
        inputFile = args[i];
    }
}

if (!inputFile) {
    console.error('Usage: node scan.js <file.d.ts> [--filter "Pattern*"] [--namespace "NS"]');
    process.exit(1);
}

// ============================================================
// TypeScript Compiler API setup
// ============================================================
const sourceText = readFileSync(inputFile, 'utf8');
const sourceFile = ts.createSourceFile(
    inputFile,
    sourceText,
    ts.ScriptTarget.Latest,
    true
);

// ============================================================
// Type mapping: TS types → schema-compatible type strings
// ============================================================
function mapType(typeNode) {
    if (!typeNode) return "System.Object";

    switch (typeNode.kind) {
        case ts.SyntaxKind.StringKeyword:
            return "System.String";
        case ts.SyntaxKind.NumberKeyword:
            return "System.Int32";
        case ts.SyntaxKind.BooleanKeyword:
            return "System.Boolean";
        case ts.SyntaxKind.VoidKeyword:
            return "System.Void";
        case ts.SyntaxKind.AnyKeyword:
        case ts.SyntaxKind.UnknownKeyword:
            return "System.Object";
        case ts.SyntaxKind.NullKeyword:
        case ts.SyntaxKind.UndefinedKeyword:
            return "System.Object";
        case ts.SyntaxKind.ArrayType:
            return "System.Object";  // arrays → generic object for now
        case ts.SyntaxKind.TypeReference:
            if (typeNode.typeName) {
                const name = typeNode.typeName.getText(sourceFile);
                if (name === 'Promise') return "System.Object";
                if (name === 'Array') return "System.Object";
                return (namespace ? namespace + "." : "") + name;
            }
            return "System.Object";
        case ts.SyntaxKind.UnionType:
            // For unions, take the first non-null/undefined type
            for (const member of typeNode.types) {
                if (member.kind !== ts.SyntaxKind.NullKeyword &&
                    member.kind !== ts.SyntaxKind.UndefinedKeyword) {
                    return mapType(member);
                }
            }
            return "System.Object";
        case ts.SyntaxKind.FunctionType:
            return "System.Object";  // function types → object
        default:
            return "System.Object";
    }
}

// ============================================================
// AST walking — extract classes and interfaces
// ============================================================
function matchesFilter(name) {
    if (!filterPattern) return true;
    // Simple glob matching: "HTML*" matches "HTMLElement"
    const pattern = filterPattern
        .replace(/\*/g, '.*')
        .replace(/\?/g, '.');
    return new RegExp('^' + pattern + '$').test(name);
}

function extractParams(params) {
    return params.map(p => ({
        name: p.name ? p.name.getText(sourceFile) : "arg",
        type: mapType(p.type)
    }));
}

function extractMembers(node) {
    const properties = [];
    const methods = [];
    const events = [];
    const constructors = [];

    const members = node.members || [];
    for (const member of members) {
        const memberName = member.name ? member.name.getText(sourceFile) : null;
        if (!memberName) {
            // Constructor
            if (ts.isConstructSignatureDeclaration(member) || ts.isConstructorDeclaration(member)) {
                constructors.push({ params: extractParams(member.parameters || []) });
            }
            continue;
        }

        if (ts.isPropertySignature(member) || ts.isPropertyDeclaration(member)) {
            const prop = {
                name: memberName,
                type: mapType(member.type),
                canRead: true,
                canWrite: !member.modifiers?.some(m => m.kind === ts.SyntaxKind.ReadonlyKeyword)
            };
            properties.push(prop);

            // Detect event-like properties (onX pattern)
            if (memberName.startsWith('on') && memberName.length > 2) {
                const eventName = memberName.substring(2);
                events.push({
                    name: eventName,
                    handlerType: mapType(member.type)
                });
            }
        }

        if (ts.isMethodSignature(member) || ts.isMethodDeclaration(member)) {
            methods.push({
                name: memberName,
                returnType: mapType(member.type),
                params: extractParams(member.parameters || [])
            });
        }
    }

    // If no explicit constructors, add a default one
    if (constructors.length === 0) {
        constructors.push({ params: [] });
    }

    return { properties, methods, events, constructors };
}

function getHeritage(node) {
    const hierarchy = [];
    if (node.heritageClauses) {
        for (const clause of node.heritageClauses) {
            for (const type of clause.types) {
                const name = type.expression.getText(sourceFile);
                hierarchy.push((namespace ? namespace + "." : "") + name);
            }
        }
    }
    return hierarchy;
}

const types = [];

function visit(node) {
    if (ts.isClassDeclaration(node) || ts.isInterfaceDeclaration(node)) {
        const name = node.name ? node.name.getText(sourceFile) : null;
        if (!name || !matchesFilter(name)) {
            ts.forEachChild(node, visit);
            return;
        }

        const isAbstract = node.modifiers?.some(m => m.kind === ts.SyntaxKind.AbstractKeyword) || false;
        const { properties, methods, events, constructors } = extractMembers(node);
        const hierarchy = getHeritage(node);
        const fullName = (namespace ? namespace + "." : "") + name;

        types.push({
            fullName,
            namespace: namespace || "",
            name,
            baseType: hierarchy.length > 0 ? hierarchy[0] : null,
            isAbstract: ts.isInterfaceDeclaration(node) ? true : isAbstract,
            constructors,
            properties,
            methods,
            events,
            hierarchy
        });
    }

    ts.forEachChild(node, visit);
}

visit(sourceFile);

// ============================================================
// Output JSON
// ============================================================
const output = {
    assembly: basename(inputFile, '.d.ts'),
    types
};

console.log(JSON.stringify(output, null, 2));
