#!/usr/bin/env python3
"""WebGPU binding generator: webgpu.idl -> stdlib/webgpu.fpp + glue tables.

The model the emitters consume is deliberately dumb JSON: enums (string
mapped), dictionaries (records with optional fields), interfaces (int-handle
classes), typedefs, namespaces, includes. Run with 'model' to dump it.
"""
import re, sys, json

def strip_comments(s):
    s = re.sub(r'//[^\n]*', '', s)
    s = re.sub(r'/\*.*?\*/', '', s, flags=re.S)
    return s

def parse(idl):
    idl = strip_comments(idl)
    # drop extended attributes that precede declarations
    idl = re.sub(r'\[[^\]]+\]\s*', '', idl)
    out = {'enums': {}, 'dicts': {}, 'interfaces': {}, 'typedefs': {},
           'namespaces': {}, 'includes': [], 'flags': {}}
    # enum X { "a", "b" };
    for m in re.finditer(r'enum\s+(\w+)\s*\{([^}]*)\}\s*;', idl):
        vals = re.findall(r'"([^"]*)"', m.group(2))
        out['enums'][m.group(1)] = vals
    # typedefs (incl. flag typedefs like GPUBufferUsageFlags)
    for m in re.finditer(r'typedef\s+(.+?)\s+(\w+)\s*;', idl):
        out['typedefs'][m.group(2)] = m.group(1).strip()
    # dictionary X [: Base] { members }; — BRACE-BALANCED (defaults like
    # `= {}` live inside bodies)
    def balanced(src, start):
        depth, i = 0, start
        while i < len(src):
            if src[i] == '{': depth += 1
            elif src[i] == '}':
                depth -= 1
                if depth == 0: return src[start + 1:i], i
            i += 1
        return src[start + 1:], len(src)
    for m in re.finditer(r'dictionary\s+(\w+)(?:\s*:\s*(\w+))?\s*\{', idl):
        name, base = m.group(1), m.group(2)
        body, _ = balanced(idl, m.end() - 1)
        members = []
        for stmt in body.split(';'):
            stmt = stmt.strip()
            if not stmt: continue
            mm = re.match(r'^(required\s+)?(.+?)\s+(\w+)(?:\s*=\s*(.+))?$', stmt, flags=re.S)
            if mm:
                req, ty, mname, dflt = mm.group(1), mm.group(2).strip(), mm.group(3), mm.group(4)
                members.append({'name': mname, 'type': ty, 'required': bool(req),
                                'default': dflt.strip() if dflt else None})
        out['dicts'][name] = {'base': base, 'members': members}
    # interface / namespace bodies — BRACE-BALANCED like dictionaries
    # (method defaults such as `= {}` live inside)
    for kind, rx in [('interfaces', r'interface\s+(?:mixin\s+)?(\w+)(?:\s*:\s*(\w+))?\s*\{'),
                     ('namespaces', r'namespace\s+(\w+)\s*\{')]:
        for m in re.finditer(rx, idl):
            if kind == 'interfaces':
                name, base = m.group(1), m.group(2)
            else:
                name, base = m.group(1), None
            body, _ = balanced(idl, m.end() - 1)
            # PARTIAL declarations merge into the first
            prev = out[kind].get(name)
            attrs = prev['attrs'] if prev else []
            methods = prev['methods'] if prev else []
            consts = prev['consts'] if prev else []
            if prev and prev.get('base') and not base:
                base = prev['base']
            for line in body.split(';'):
                line = line.strip()
                if not line: continue
                cm = re.match(r'const\s+([\w\s]+?)\s+(\w+)\s*=\s*(.+)$', line)
                if cm:
                    consts.append({'name': cm.group(2), 'value': cm.group(3).strip()})
                    continue
                am = re.match(r'(?:readonly\s+)?attribute\s+(.+?)\s+(\w+)$', line)
                if am:
                    attrs.append({'name': am.group(2), 'type': am.group(1).strip(),
                                  'readonly': line.startswith('readonly')})
                    continue
                fm = re.match(r'([\w<>\?\s]+?)\s+(\w+)\s*\((.*)\)$', line, flags=re.S)
                if fm:
                    ret, mname, args = fm.group(1).strip(), fm.group(2), fm.group(3)
                    arglist = []
                    if args.strip():
                        for a in split_args(args):
                            aa = re.match(r'(optional\s+)?(.+?)\s+(\w+)(?:\s*=\s*(.+))?$', a.strip(), flags=re.S)
                            if aa:
                                arglist.append({'name': aa.group(3), 'type': aa.group(2).strip(),
                                                'optional': bool(aa.group(1)),
                                                'default': aa.group(4).strip() if aa.group(4) else None})
                    methods.append({'name': mname, 'ret': ret, 'args': arglist})
            out[kind][name] = {'base': base, 'attrs': attrs, 'methods': methods, 'consts': consts}
    for m in re.finditer(r'(\w+)\s+includes\s+(\w+)\s*;', idl):
        out['includes'].append([m.group(1), m.group(2)])
    return out

def split_args(s):
    # comma split respecting <> and () nesting
    parts, depth, cur = [], 0, ''
    for ch in s:
        if ch in '<(': depth += 1
        elif ch in '>)': depth -= 1
        if ch == ',' and depth == 0:
            parts.append(cur); cur = ''
        else: cur += ch
    if cur.strip(): parts.append(cur)
    return parts

if __name__ == '__main__':
    model = parse(open('tools/webgpu.idl').read())
    if 'model' in sys.argv:
        print(json.dumps(model, indent=1))
    else:
        print('enums', len(model['enums']), '| dicts', len(model['dicts']),
              '| interfaces', len(model['interfaces']), '| typedefs', len(model['typedefs']),
              '| namespaces', len(model['namespaces']), '| includes', len(model['includes']))
        # sanity: the hello-triangle surface must be present
        for need in ['GPUTextureFormat', 'GPULoadOp']:
            assert need in model['enums'], need
        for need in ['GPURenderPipelineDescriptor', 'GPURenderPassColorAttachment']:
            assert need in model['dicts'], need
        for need in ['GPUDevice', 'GPUCommandEncoder', 'GPURenderPassEncoder', 'GPUCanvasContext']:
            assert need in model['interfaces'], need
        print('hello-triangle surface: present')

# ---- emitter ---------------------------------------------------------------

def pascal(name):
    parts = re.split(r'[-_ ]', name)
    out = ''.join(p[:1].upper() + p[1:] for p in parts if p)
    if out and out[0].isdigit():
        # "1d" -> "D1", "2d-array" -> "D2Array"
        m = re.match(r'(\d+)(\w)(.*)', out)
        out = m.group(2).upper() + m.group(1) + m.group(3)
    return out

def resolve(model, ty):
    seen = set()
    while ty in model['typedefs'] and ty not in seen:
        seen.add(ty)
        ty = model['typedefs'][ty]
    return ty

def fpp_type(model, ty):
    """IDL type -> (fpp type, kind) — kind drives marshaling."""
    ty = ty.strip()
    if ty.endswith('?'): ty = ty[:-1].strip()
    ty = resolve(model, ty)
    m = re.match(r'Promise<(.+)>$', ty)
    if m:
        inner, k = fpp_type(model, m.group(1).strip())
        return ('Future<%s>' % inner, ('future', k))
    m = re.match(r'sequence<(.+)>$', ty)
    if m:
        inner, k = fpp_type(model, m.group(1).strip())
        return ('%s[]' % inner, ('seq', k, inner))
    if ty.startswith('(') or ' or ' in ty:
        # union: a dictionary alternative wins (record + optional fields);
        # else the LAST interface alternative (samples pass views, and
        # `(GPUTexture or GPUTextureView)` lists the view last); else raw
        parts = [resolve(model, p.strip().rstrip('?')) for p in re.split(r'\s+or\s+', ty.strip('() '))]
        for part in parts:
            if part in model['enums']:
                return fpp_type(model, part)   # `layout: "auto"` and kin
        for part in parts:
            if part in model['dicts']:
                return fpp_type(model, part)
        for part in reversed(parts):
            if part in model['interfaces']:
                return fpp_type(model, part)
        return ('JsObj', ('raw',))
    prim = {'boolean': ('bool', ('bool',)), 'undefined': ('unit', ('unit',)),
            'DOMString': ('string', ('string',)), 'USVString': ('string', ('string',)),
            'float': ('float', ('num',)), 'double': ('float', ('num',)),
            'unrestricted float': ('float', ('num',)), 'unrestricted double': ('float', ('num',)),
            'long long': ('float', ('num',)), 'unsigned long long': ('float', ('num',)),
            'unsigned long': ('int', ('int',)), 'long': ('int', ('int',)),
            'unsigned short': ('int', ('int',)), 'short': ('int', ('int',)),
            'octet': ('int', ('int',)), 'any': ('JsObj', ('raw',)), 'object': ('JsObj', ('raw',))}
    if ty in prim: return prim[ty]
    if ty in model['enums']: return (ty, ('enum', ty))
    if ty in model['dicts']: return (ty, ('dict', ty))
    if ty in model['interfaces']:
        # only GPU-prefixed non-mixin interfaces are emitted as classes;
        # anything else crosses raw
        if ty.startswith('GPU') and ty not in model.get('mixins', set()):
            return (ty, ('iface', ty))
        return ('JsObj', ('raw',))
    return ('JsObj', ('raw',))

def to_js(model, kind, expr):
    k = kind[0]
    if k == 'bool': return 'Js.ofBool (%s)' % expr
    if k == 'string': return 'Js.ofString (%s)' % expr
    if k == 'num': return 'Js.ofNum (%s)' % expr
    if k == 'int': return 'Js.ofNum (float (%s))' % expr
    if k == 'enum': return 'Marshal.%sJs (%s)' % (kind[1], expr)
    if k == 'dict': return 'Marshal.%sJs (%s)' % (kind[1], expr)
    if k == 'iface': return 'Js.handle (%s).H' % expr
    if k == 'seq': return 'Marshal.SeqJs (fun x -> %s) (%s)' % (to_js(model, kind[1], 'x'), expr)
    return expr

def of_js(model, kind, expr):
    k = kind[0]
    if k == 'bool': return 'Js.toBool (%s)' % expr
    if k == 'string': return 'Js.toString (%s)' % expr
    if k == 'num': return 'Js.toNum (%s)' % expr
    if k == 'int': return 'int (Js.toNum (%s))' % expr
    if k == 'enum': return 'Marshal.%sOfJs (Js.toString (%s))' % (kind[1], expr)
    if k == 'iface': return None  # handled by caller (register + watch)
    if k == 'unit': return None
    return expr

# ---- the binary command/record protocol -----------------------------------
# One growable f64 stream wasm-side (a pinned POD array), one side JsObj
# array for strings and raw objects, ONE jsx import (gpuRun) that decodes
# and executes. Encoder-pass methods only APPEND (one crossing per pass);
# every other migrated call appends and flushes (one crossing per call,
# descriptor records included). Slots: numbers/ints as themselves, bools
# 0/1, enums as their int, handles as ints, strings/raws as side-array
# indices, optionals as a present-tag slot, sequences as count+elements,
# records inline field by field.

ENCODER_IFACES = {'GPUCommandEncoder', 'GPURenderPassEncoder',
                  'GPUComputePassEncoder', 'GPURenderBundleEncoder'}

def dict_members(model, dname):
    members, seen, cur, chain = [], set(), dname, []
    while cur and cur in model['dicts']:
        chain.append(cur)
        cur = model['dicts'][cur]['base']
    for cn in reversed(chain):
        for mm in model['dicts'][cn]['members']:
            if mm['name'] not in seen:
                seen.add(mm['name']); members.append(mm)
    return members

def bin_encodable(kind):
    k = kind[0]
    if k in ('num', 'int', 'bool', 'enum', 'iface', 'string', 'raw', 'dict'):
        return True
    if k == 'seq': return bin_encodable(kind[1])
    return False

def bin_ret(rk):
    return rk[0] in ('unit', 'iface', 'num', 'int', 'bool')

def emit_bin(a, ind, model, kind, expr, depth=0):
    """wasm-side encode STATEMENTS for one value of `kind`."""
    k = kind[0]
    p = ' ' * ind
    if k == 'num': a(p + 'GpuVm.F (%s)' % expr)
    elif k == 'int': a(p + 'GpuVm.F (float (%s))' % expr)
    elif k == 'bool': a(p + 'GpuVm.F (if %s then 1.0 else 0.0)' % expr)
    elif k == 'enum': a(p + 'GpuVm.F (float (int (%s)))' % expr)
    elif k == 'iface': a(p + 'GpuVm.F (float ((%s).H))' % expr)
    elif k == 'string': a(p + 'GpuVm.S (%s)' % expr)
    elif k == 'raw': a(p + 'GpuVm.O (%s)' % expr)
    elif k == 'dict': a(p + 'Marshal.%sBin (%s)' % (kind[1], expr))
    elif k == 'seq':
        v = 'bs%d' % depth
        a(p + 'let %s = %s' % (v, expr))
        a(p + 'GpuVm.F (float (Array.length %s))' % v)
        a(p + 'for bi%d in 0 .. Array.length %s - 1 do' % (depth, v))
        emit_bin(a, ind + 4, model, kind[1], '%s.[bi%d]' % (v, depth), depth + 1)
    else:
        raise Exception('unencodable kind ' + k)

def js_read(model, kind):
    """JS decode EXPRESSION for one value of `kind` — reads the
    module-scope cursor (A/I/S), which V8 keeps in registers where a
    cursor OBJECT cost a property read-modify-write per slot."""
    k = kind[0]
    if k in ('num', 'int'): return 'A[I++]'
    if k == 'bool': return '!!A[I++]'
    if k == 'enum': return 'E_%s[A[I++]]' % kind[1]
    if k == 'iface': return 'H(A[I++])'
    if k in ('string', 'raw'): return 'S[A[I++]]'
    if k == 'dict': return 'D_%s()' % kind[1]
    if k == 'seq':
        return ('(() => { const m = A[I++], r = new Array(m); '
                'for (let j = 0; j < m; j++) r[j] = %s; return r; })()'
                % js_read(model, kind[1]))
    raise Exception('undecodable kind ' + k)

def collect_ops(model):
    """The opcode registry, in emission order. One opcode per MIGRATED
    method; the all-optional bare form shares its With-form's opcode
    (it encodes every tag 0). Entry: (iface, jsName, ret-kind, args as
    (name, kind, optional), batched)."""
    ops, index = [], {}
    for iname, iface in model['interfaces'].items():
        if not iname.startswith('GPU') or iname in model['mixins']: continue
        seen_methods = set()
        for me in iface['methods']:
            if me['name'] in seen_methods: continue
            seen_methods.add(me['name'])
            rt, rk = fpp_type(model, me['ret'])
            if rk[0] in ('dict', 'seq'): rk = ('raw',)
            if rk[0] == 'future': continue
            if not bin_ret(rk): continue
            args = []
            ok = True
            for ar in me['args']:
                _, ak = fpp_type(model, ar['type'])
                if not bin_encodable(ak): ok = False
                args.append((ar['name'], ak, ar['optional']))
            if not ok: continue
            batched = rk[0] == 'unit' and iname in ENCODER_IFACES
            index[(iname, me['name'])] = len(ops)
            ops.append((iname, me['name'], rk, args, batched))
    return ops, index

def emit(model):
    # `A includes B`: mixin members join the including interface; the
    # mixins themselves are not emitted
    mixin_names = set()
    for target, mixin in model['includes']:
        if mixin in model['interfaces'] and target in model['interfaces']:
            mixin_names.add(mixin)
            for lst in ('attrs', 'methods', 'consts'):
                model['interfaces'][target][lst] = \
                    model['interfaces'][target][lst] + model['interfaces'][mixin][lst]
    model['mixins'] = mixin_names
    # interface INHERITANCE flattens like dict inheritance: a subclass
    # answers its base's members (GPUValidationError.message lives on
    # GPUError). Snapshot first so a multi-level chain cannot double-fold.
    orig = {n: (list(i['attrs']), list(i['methods']), list(i['consts']))
            for n, i in model['interfaces'].items()}
    for iname, iface in model['interfaces'].items():
        cur, depth = iface.get('base'), 0
        while cur and cur in orig and depth < 8:
            battrs, bmethods, bconsts = orig[cur]
            have = {a['name'] for a in iface['attrs']}
            iface['attrs'] = iface['attrs'] + [a for a in battrs if a['name'] not in have]
            have = {m['name'] for m in iface['methods']}
            iface['methods'] = iface['methods'] + [m for m in bmethods if m['name'] not in have]
            iface['consts'] = iface['consts'] + bconsts
            cur, depth = model['interfaces'][cur].get('base'), depth + 1
    ops, opidx = collect_ops(model)
    model['ops'] = ops
    L = []
    a = L.append
    a('// GENERATED by tools/webgpu-gen.py from tools/webgpu.idl — do not edit.')
    a('// The complete WebGPU surface: real enums, record descriptors with')
    a('// optional fields, INT-HANDLE object wrappers (a strong JS-side table,')
    a('// freed by a FinalizationRegistry watching these wasm wrappers), and')
    a('// Future<...> for every Promise. Browser-only: guard uses with #if WASM.')
    a('module WebGpu')
    a('')
    # enums
    for en, vals in model['enums'].items():
        a('type %s =' % en)
        for i, v in enumerate(vals):
            a('    | %s = %d' % (pascal(v), i))
        a('')
    # flag namespaces (GPUBufferUsage etc): constants as ints
    for nn, ns in model['namespaces'].items():
        if not ns['consts']: continue
        a('module %s =' % nn)
        for c in ns['consts']:
            a('    let %s : int = %s' % (pascal(c['name'].lower()), int(c['value'], 0)))
        a('')
    # the binary command stream: one pinned POD f64 buffer, a side JsObj
    # array for strings/raws, one jsx import that decodes and executes.
    # The JS half is stdlib/webgpu-vm.mjs (generated alongside); pages pass
    # it to instantiate as { vms: [gpuVm] }.
    a('[<JsImport>]')
    a('extern let gpuRun : int -> int -> JsObj -> float')
    a('')
    a('module GpuVm =')
    a('    [<Struct>]')
    a('    type Slot = { mutable V : float }')
    a('    let mutable buf : Slot[] = Array.zeroCreate 1024')
    a('    // pinned ONCE and kept pinned: writes to a pinned POD array land')
    a('    // in linear memory directly, so a flush passes the address with')
    a('    // no copy — and no per-flush balloc (the bump allocator never')
    a('    // frees, and pinning per call leaked the buffer each crossing)')
    a('    let mutable addr : nativeint = Array.pin buf')
    a('    let mutable count = 0')
    a('    let mutable strs : JsObj = Js.undefined ()')
    a('    let mutable strCount = 0')
    a('    let F (v : float) : unit =')
    a('        (if count >= Array.length buf then')
    a('            let nb : Slot[] = Array.zeroCreate (Array.length buf * 2)')
    a('            let na = Array.pin nb')
    a('            Memory.copy na addr (count * 8)')
    a('            Array.unpin buf |> ignore')
    a('            buf <- nb')
    a('            addr <- na)')
    a('        // a raw f64.store: the array IS pinned, linear memory is its')
    a('        // canonical storage — this skips the per-slot $hwset helper')
    a('        Memory.storeFloat (addr + nativeint (count <<< 3)) v')
    a('        count <- count + 1')
    a('    let S (s : string) : unit =')
    a('        (if strCount = 0 then strs <- Js.newArr ())')
    a('        Js.push strs (Js.ofString s)')
    a('        F (float strCount)')
    a('        strCount <- strCount + 1')
    a('    let O (o : JsObj) : unit =')
    a('        (if strCount = 0 then strs <- Js.newArr ())')
    a('        Js.push strs o')
    a('        F (float strCount)')
    a('        strCount <- strCount + 1')
    a('    /// send the stream: pending batched ops run first, the LAST')
    a('    /// op\'s result comes back. One boundary crossing.')
    a('    let Call () : float =')
    a('        let r = gpuRun (int addr) count strs')
    a('        count <- 0')
    a('        strCount <- 0')
    a('        strs <- Js.undefined ()')
    a('        r')
    a('    /// order fence for DIRECT calls: whatever is recorded must run')
    a('    /// before the direct call observes encoder state')
    a('    let Barrier () : unit =')
    a('        if count > 0 then Call () |> ignore')
    a('')
    # the chain: interfaces, dicts, Marshal
    first = True
    def hdr(name, suffix):
        nonlocal first
        kw = 'type' if first else 'and'
        first = False
        return '%s %s%s' % (kw, name, suffix)
    for iname, iface in model['interfaces'].items():
        if not iname.startswith('GPU') or iname in model['mixins']: continue
        a(hdr(iname, '(h : int) ='))
        a('    member x.H : int = h')
        for at in iface['attrs']:
            t, k = fpp_type(model, at['type'])
            if k[0] in ('dict', 'seq'): t, k = 'JsObj', ('raw',)
            get = 'Js.get (Js.handle h) "%s"' % at['name']
            if k[0] == 'future':
                a('    member x.%s : %s =' % (pascal(at['name']), t))
                body_wrap(a, model, k, get, t)
            elif k[0] == 'iface':
                a('    member x.%s : %s =' % (pascal(at['name']), t))
                a('        let r = Js.register (%s)' % get)
                a('        let w = %s r' % t)
                a('        Js.watch (box w) r')
                a('        w')
            else:
                conv = of_js(model, k, get)
                if conv: a('    member x.%s : %s = %s' % (pascal(at['name']), t, conv))
        seen_methods = set()
        for me in iface['methods']:
            # same-name IDL overloads: keep the FIRST form (same-name F++
            # member overloads trip selection crosstalk)
            if me['name'] in seen_methods: continue
            seen_methods.add(me['name'])
            rt, rk = fpp_type(model, me['ret'])
            # dict/seq RETURNS have no reverse marshal (v1): raw JsObj
            if rk[0] in ('dict', 'seq'): rt, rk = 'JsObj', ('raw',)
            if rk[0] == 'future' and rk[1][0] in ('dict', 'seq'):
                rt, rk = 'Future<JsObj>', ('future', ('raw',))
            args = []
            for ar in me['args']:
                at_, ak = fpp_type(model, ar['type'])
                args.append((ar['name'], at_, ak, ar['optional']))
            all_opt = bool(args) and all(opt for _, _, _, opt in args)
            mname = pascal(me['name'])
            op = opidx.get((iname, me['name']))
            orig_args = list(args)   # (name, t, kind, optional) as declared

            def bin_body(present):
                # opcode, receiver, ONE presence bitmask when the method has
                # optionals, then each DECLARED arg in order — an optional
                # writes its value only when its bit is set. `present` is the
                # local naming: None = the bare all-optional form (mask 0),
                # 'self' = args are locals by their own names.
                _, _, brk, bargs, batched = ops[op]
                a('        GpuVm.F %d.0' % op)
                a('        GpuVm.F (float h)')
                optixs = [j for j, (_, _, o2) in enumerate(bargs) if o2]
                if optixs:
                    if present is None:
                        a('        GpuVm.F 0.0')
                    elif all_opt:
                        a('        GpuVm.F %d.0' % ((1 << len(optixs)) - 1))
                    else:
                        bits = ' + '.join(
                            '(match %s with Some _ -> %d | None -> 0)'
                            % (bargs[j][0], 1 << bi) for bi, j in enumerate(optixs))
                        a('        GpuVm.F (float (%s))' % bits)
                for n2, k2, opt2 in bargs:
                    if present is None:
                        pass   # bare form: nothing written beyond the mask
                    elif opt2 and not all_opt:
                        a('        (match %s with' % n2)
                        a('         | Some v ->')
                        emit_bin(a, 13, model, k2, 'v')
                        a('         | None -> ())')
                    else:
                        # required — or the With form, where every declared
                        # optional is written present
                        emit_bin(a, 8, model, k2, n2)
                if batched: return
                if brk[0] == 'unit':
                    a('        GpuVm.Call () |> ignore')
                elif brk[0] == 'iface':
                    a('        let r = int (GpuVm.Call ())')
                    a('        let w = %s r' % brk[1])
                    a('        Js.watch (box w) r')
                    a('        w')
                elif brk[0] == 'num':
                    a('        GpuVm.Call ()')
                elif brk[0] == 'int':
                    a('        int (GpuVm.Call ())')
                elif brk[0] == 'bool':
                    a('        GpuVm.Call () <> 0.0')

            if all_opt:
                # JS samples call these bare: the bare form keeps the name;
                # the with-arguments form is NAMED (`CreateViewWith`) —
                # same-name overloads trip a selector bug, see
                # tests/known-issues/member-overload-crosstalk
                a('    member x.%s () : %s =' % (mname, rt))
                if op is not None:
                    bin_body(None)
                else:
                    a('        GpuVm.Barrier ()')
                    call0 = 'Js.call0 (Js.handle h) "%s"' % me['name']
                    body_wrap(a, model, rk, call0, rt)
                args = [(n, t, k2, False) for n, t, k2, _ in args]
                mname = mname + 'With'
            sig = ', '.join('%s%s : %s' % ('?' if opt else '', n, t) for n, t, _, opt in args)
            a('    member x.%s (%s) : %s =' % (mname, sig, rt))
            if op is not None:
                bin_body('self')
            else:
                # DIRECT (futures, rich returns): the fence first — whatever
                # the stream recorded must run before this call observes it
                a('        GpuVm.Barrier ()')
                # marshal each arg to a JsObj local
                for n, t, ak, opt in args:
                    if opt:
                        a('        let %s_j = (match %s with Some v -> %s | None -> Js.undefined ())'
                          % (n, n, to_js(model, ak, 'v')))
                    else:
                        a('        let %s_j = %s' % (n, to_js(model, ak, n)))
                call = 'Js.call%d (Js.handle h) "%s"%s' % (
                    len(args), me['name'], ''.join(' %s_j' % n for n, _, _, _ in args))
                body_wrap(a, model, rk, call, rt)
            if iname == 'GPUQueue' and me['name'] == 'writeBuffer':
                # the generic sibling: any pinnable array, pin scoped
                a('    member x.WriteBuffer (buffer : GPUBuffer, bufferOffset : float, data : \'a[]) : unit when Unmanaged<\'a> =')
                a('        GpuVm.Barrier ()')
                a('        let p = Array.pin data')
                a('        let v = Js.viewU8 p (Array.byteSize data)')
                a('        Js.call5 (Js.handle h) "writeBuffer" (Js.handle (buffer).H) (Js.ofNum (bufferOffset)) v (Js.undefined ()) (Js.undefined ()) |> ignore')
                a('        Array.unpin data |> ignore')
        a('')
    for dname, d in model['dicts'].items():
        # flatten inheritance: base members join the record
        members, seen, cur = [], set(), dname
        chain = []
        while cur and cur in model['dicts']:
            chain.append(cur)
            cur = model['dicts'][cur]['base']
        for cn in reversed(chain):
            for mm in model['dicts'][cn]['members']:
                if mm['name'] not in seen:
                    seen.add(mm['name']); members.append(mm)
        a(hdr(dname, ' = {'))
        for mm in members:
            t, k = fpp_type(model, mm['type'])
            q = '' if mm['required'] else '?'
            a('    %s%s : %s' % (q, pascal(mm['name']), t))
        a('    }')
        a('')
    # Marshal statics close the chain
    a('and Marshal =')
    a('    static member SeqJs (f : \'a -> JsObj) (xs : \'a[]) : JsObj =')
    a('        let a = Js.newArr ()')
    a('        let mutable i = 0')
    a('        while i < xs.Length do')
    a('            Js.push a (f xs.[i])')
    a('            i <- i + 1')
    a('        a')
    for en, vals in model['enums'].items():
        a('    static member %sJs (v : %s) : JsObj =' % (en, en))
        a('        Js.ofString (match v with')
        for v in vals:
            a('                     | %s.%s -> "%s"' % (en, pascal(v), v))
        a('                     | _ -> "%s")' % vals[0])
        a('    static member %sOfJs (s : string) : %s =' % (en, en))
        a('        (match s with')
        for v in vals:
            a('         | "%s" -> %s.%s' % (v, en, pascal(v)))
        a('         | _ -> %s.%s)' % (en, pascal(vals[0])))
    for dname, d in model['dicts'].items():
        members, seen, cur, chain = [], set(), dname, []
        while cur and cur in model['dicts']:
            chain.append(cur)
            cur = model['dicts'][cur]['base']
        for cn in reversed(chain):
            for mm in model['dicts'][cn]['members']:
                if mm['name'] not in seen:
                    seen.add(mm['name']); members.append(mm)
        a('    static member %sJs (r : %s) : JsObj =' % (dname, dname))
        a('        let o = Js.newObj ()')
        for mm in members:
            t, k = fpp_type(model, mm['type'])
            f = pascal(mm['name'])
            if mm['required']:
                a('        Js.set o "%s" (%s)' % (mm['name'], to_js(model, k, 'r.%s' % f)))
            else:
                a('        (match r.%s with' % f)
                a('         | Some v -> Js.set o "%s" (%s)' % (mm['name'], to_js(model, k, 'v')))
                a('         | None -> ())')
        a('        o')
    # the BINARY writers: same flattening, into the GpuVm stream — one
    # boundary crossing per CALL instead of one per field
    for dname, d in model['dicts'].items():
        members = dict_members(model, dname)
        a('    static member %sBin (r : %s) : unit =' % (dname, dname))
        if not members:
            a('        ()')
            continue
        for mm in members:
            t, k = fpp_type(model, mm['type'])
            f = pascal(mm['name'])
            if mm['required']:
                emit_bin(a, 8, model, k, 'r.%s' % f)
            else:
                a('        (match r.%s with' % f)
                a('         | Some v ->')
                a('             GpuVm.F 1.0')
                emit_bin(a, 13, model, k, 'v')
                a('         | None -> GpuVm.F 0.0)')
    a('')
    # cross-file class CONSTRUCTORS do not lower (known compiler gap);
    # these same-file helpers are the wrap points other files call
    for iname in model['interfaces']:
        if iname.startswith('GPU') and iname not in model['mixins']:
            a('let Wrap%s (h : int) : %s = %s h' % (iname, iname, iname))
    a('')
    a('/// navigator.gpu — the entry point')
    a('let Gpu () : GPU =')
    a('    let r = Js.register (Js.get (Js.global_ "navigator") "gpu")')
    a('    let w = GPU r')
    a('    Js.watch (box w) r')
    a('    w')
    return '\n'.join(L) + '\n'

def body_wrap(a, model, rk, call, rt):
    k = rk[0]
    if k == 'future':
        inner_k = rk[1]
        a('        future {')
        a('            let! p = Js.futureOf (%s)' % call)
        ik = inner_k[0]
        if ik == 'iface':
            a('            let r = Js.register p')
            a('            let w = %s r' % inner_k[1])
            a('            Js.watch (box w) r')
            a('            return w')
        elif ik == 'unit':
            a('            return (let _u = p in ())')
        else:
            conv = of_js(model, inner_k, 'p')
            a('            return %s' % (conv if conv else 'p'))
        a('        }')
    elif k == 'iface':
        a('        let r = Js.register (%s)' % call)
        a('        let w = %s r' % rk[1])
        a('        Js.watch (box w) r')
        a('        w')
    elif k == 'unit':
        a('        %s |> ignore' % call)
    else:
        conv = of_js(model, rk, call)
        a('        %s' % (conv if conv else call))

def emit_vm(model):
    """stdlib/webgpu-vm.mjs — the JS half of the protocol: enum tables,
    per-record decoders, the opcode table, and the single entry point.
    Pages pass it to instantiate: { vms: [gpuVm] }."""
    ops = model['ops']
    L = []
    a = L.append
    a('// GENERATED by tools/webgpu-gen.py — do not edit. The JS half of the')
    a('// WebGPU binary protocol: decoders for every descriptor record and')
    a('// the command-stream interpreter. Slots are f64: numbers as')
    a('// themselves, bools/enums/handles as ints, strings and raw objects')
    a('// as indices into the side array, optionals tag-first, sequences')
    a('// count-first, records inline.')
    a('export const gpuVm = ({ mem, h: H, reg: REG }) => {')
    a('  // the cursor: module-scope lets, set per gpuRun, register-friendly')
    a('  let A = null, I = 0, S = null;')
    for en, vals in model['enums'].items():
        a('  const E_%s = [%s];' % (en, ', '.join('"%s"' % v for v in vals)))
    for dname in model['dicts']:
        members = dict_members(model, dname)
        a('  const D_%s = () => {' % dname)
        a('    const o = {};')
        for mm in members:
            _, k = fpp_type(model, mm['type'])
            if mm['required']:
                a('    o.%s = %s;' % (mm['name'], js_read(model, k)))
            else:
                a('    if (A[I++]) o.%s = %s;' % (mm['name'], js_read(model, k)))
        a('    return o;')
        a('  };')
    # the interpreter: ONE function, ONE switch, the cursor in true LOCALS
    # (a module-scope let read from a closure is a context slot; a local is
    # a register). Scalar args read the local cursor inline; a dict/seq arg
    # BOUNCES through the module cursor so the shared decoders stay usable.
    def local_read(kind):
        k = kind[0]
        if k in ('num', 'int'): return 'a[i++]'
        if k == 'bool': return '!!a[i++]'
        if k == 'enum': return 'E_%s[a[i++]]' % kind[1]
        if k == 'iface': return 'H(a[i++])'
        if k in ('string', 'raw'): return 's[a[i++]]'
        # dict / seq: hand the local position to the module cursor, run the
        # shared decoder, take the position back
        return '(I = i, T = %s, i = I, T)' % js_read(model, kind)
    a('  let T;')
    a('  return { gpuRun: (p, n, s) => {')
    a('    const a = new Float64Array(mem(), p >>> 0, n);')
    a('    let i = 0, r = 0, m = 0;')
    a('    A = a; S = s;')
    a('    while (i < n) {')
    a('      switch (a[i++] | 0) {')
    for idx, (iname, jsname, rk, args, batched) in enumerate(ops):
        reads = []
        bi = 0
        has_opt = any(o2 for _, _, o2 in args)
        for n2, k2, opt2 in args:
            r = local_read(k2)
            if opt2:
                r = '((m & %d) ? %s : undefined)' % (1 << bi, r)
                bi += 1
            reads.append(r)
        recv = 'H(a[i++])'
        pre = 'm = a[i++]; ' if has_opt else ''
        call = 'o.%s(%s)' % (jsname, ', '.join(reads))
        if rk[0] == 'iface': body = 'r = REG(%s);' % call
        elif rk[0] == 'bool': body = 'r = %s ? 1 : 0;' % call
        elif rk[0] == 'unit': body = '%s;' % call
        else: body = 'r = %s;' % call
        a('      /* %s.%s */' % (iname, jsname))
        a('      case %d: { const o = %s; %s%s } break;' % (idx, recv, pre, body))
    a('      }')
    a('    }')
    a('    A = null; S = null;')
    a("    return typeof r === 'number' ? r : (r ? 1 : 0);")
    a('  } };')
    a('};')
    return '\n'.join(L) + '\n'

if 'emit' in sys.argv:
    model = parse(open('tools/webgpu.idl').read())
    open('stdlib/webgpu.fpp', 'w').write(emit(model))
    # `fppVm` is the plugin name a contributed module exports (WEB.md: a
    # program built with `js stdlib/webgpu-vm.mjs` wires it with no page code)
    open('stdlib/webgpu-vm.mjs', 'w').write(emit_vm(model) + '\nexport const fppVm = gpuVm;\n')
    print('stdlib/webgpu.fpp + stdlib/webgpu-vm.mjs written')
