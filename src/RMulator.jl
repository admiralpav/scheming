mutable struct register_machine
  code::Vector{Any}
  var_table::Dict{String,Any}
  pointer::Int64
  operations::Dict{String,Function}
  goto_table::Dict{String,Int64}
  instr_count::Int64
end

struct BH
end

struct RM_pointer
  p::Int64
end

function parsetoken(tok::Vector{Char})
  s = String(tok)
  p = tryparse(Int64,s)
  if !isnothing(p)
    return p
  end
  p = tryparse(Float64,s)
  if !isnothing(p)
    return p
  end
  return s
end

function parseexpr(code::Vector{Char}, idx=1)
  out = Any[]
  tok = Char[]
  while idx <= lastindex(code)
    c = code[idx]
    if c == '('
      expr, idx = parseexpr(code, idx + 1)
      push!(out, expr)
    elseif c == ')'
      if !isempty(tok)
        push!(out, parsetoken(tok))
      end
      return out, idx + 1
    elseif c == ';'
      if !isempty(tok)
         push!(out, parsetoken(tok))
         empty!(tok)
      end
      idx = findnext((x)->x=='\n', code, idx)
    elseif c == '"'
      if !isempty(tok)
         push!(out, parsetoken(tok))
         empty!(tok)
      end
      idx2 = findnext((x)->x=='"', code, idx+1)
      tok = code[idx+1:idx2-1]
      push!(out, String(tok))
      empty!(tok)
      idx = idx2+1
    elseif isspace(c)
      if !isempty(tok)
        push!(out, parsetoken(tok))
        empty!(tok)
      end
      idx += 1
    else
      push!(tok, c)
      idx += 1
    end
  end
  if !isempty(tok)
    push!(out, parsetoken(tok))
  end
  return out, idx
end

function postparseline(l,n)
  if l isa String
    return l
  end
  if l[1] == "assign" && l[3] == "car"
    return [["assign", l[2], ["op" "vector-ref"], ["reg" "the-cars"], l[4]]]
  elseif l[1] == "assign" && l[3] == "cdr"
    return [["assign", l[2], ["op" "vector-ref"], ["reg" "the-cdrs"], l[4]]]
  elseif l[1] == "assign" && l[3] isa String && !isnothing(match(r"c[ad][ad]+r",l[3]))
    z = [x == 'a' ? ["assign", l[2], ["op" "vector-ref"], ["reg" "the-cars"], l[2]] : ["assign", l[2], ["op" "vector-ref"], ["reg" "the-cdrs"], l[2]] for x in reverse(l[3][begin+1:end-1])]
    z[1][5] = l[4]
    return z
  elseif l[1] == "assign" && l[3]=="cons"
    return [
      ["assign", ["reg", "p-1"], l[4]],
      ["assign", ["reg", "p-2"], l[5]],
      ["assign", ["reg", "p-cont"], ["label", "do-not-use-$n"]],
      ["goto", ["label", "cons"]],
      "do-not-use-$n",
      ["assign", l[2], ["reg", "p-val"]]
    ]
  elseif l[1] == "pop"
    return [
      ["assign", l[2], ["op" "vector-ref"], ["reg" "the-cars"], ["reg", "the-stack"]],
      ["assign", ["reg", "the-stack"], ["op" "vector-ref"], ["reg" "the-cdrs"], ["reg", "the-stack"]]
    ]
  elseif l[1] == "push"
    return [
      ["assign", ["reg", "p-1"], l[2]],
      ["assign", ["reg", "p-2"], ["reg", "the-stack"]],
      ["assign", ["reg", "p-cont"], ["label", "do-not-use-$n"]],
      ["goto", ["label", "cons"]],
      "do-not-use-$n",
      ["assign", ["reg", "the-stack"], ["reg", "p-val"]]
    ]
  else
    return [l]
  end
end

function postparse(code, n)
  if length(code) == 0
    return []
  else
    return [postparseline(code[1],n); postparse(code[begin+1:end], n+1)]
  end
end

function get_arg(arg,m::register_machine)
  if arg[1] == "reg"
    return m.var_table[arg[2]]
  else
    return arg[2]
  end
end

function get_args(l,m::register_machine)
  [get_arg(a,m) for a in l]
end

function make_machine(code)
  m=register_machine(code,Dict(),1,Dict(),Dict(),0)
  for idx in eachindex(code)
    item = code[idx]
    if isa(item, String)
      m.goto_table[item] = idx
    end
  end
  return m
end

function run_iteration!(m)
  m.instr_count += 1
  instr = m.code[m.pointer]
  # instr isa String ? println(instr) : nothing
  if ~isa(instr, String)
    t = instr[1]
    if t == "perform"
      m.operations[instr[begin+1][begin+1]](get_args(instr[begin+2:end],m)...)
    elseif t == "goto" || t == "branch"
      m.pointer = m.goto_table[get_arg(instr[begin+1],m)] - 1
    elseif t == "test"
      conditional = m.operations[instr[begin+1][begin+1]](get_args(instr[begin+2:end],m)...)
      if ~conditional
        m.pointer += 1
      end
    elseif t == "assign"
      at = instr[begin+2][begin]
      if at == "reg" || at == "const" || at == "label"
        m.var_table[instr[begin+1][begin+1]] = get_arg(instr[begin+2],m)
      else
        x = get_args(instr[begin+3:end],m)
        m.var_table[instr[begin+1][begin+1]] = m.operations[instr[begin+2][begin+1]](x...)
      end
    end
  end
  m.pointer += 1
  return
end

function rm_to_jl_list(item, cars::Vector{Any}, cdrs::Vector{Any})
  o = []
  while item isa RM_pointer
    push!(o,cars[item.p + 1])
    item = cdrs[item.p + 1]
  end
  return o
end

function apply_primitive(prim, args_ptr::RM_pointer, cars::Vector{Any}, cdrs::Vector{Any})
  p_table[prim](rm_to_jl_list(args_ptr,cars,cdrs)...)
end

function printdlm(x...)
  for k in x
    print(k," ")
  end
  println()
end

function setup_machine!(m::register_machine, lisp)
  m.operations = Dict(
    "+" => +,
    "-" => -,
    "/" => /,
    "*" => *,
    "=" => ==,
    "eq?" => ==,
    "equal?" => ==,
    ">" => >,
    "<" => <,
    "pointer?" => (x)->isa(x,RM_pointer),
    "make-pointer" => (x::Int64)->RM_pointer(x),
    "address" => (x::RM_pointer)->x.p,
    "increment-pointer" => (x::RM_pointer)->RM_pointer(x.p+1),
    "vector-grow" => (a::Vector{Any},b::Int64)->copyto!(Vector{Any}(undef,b),a),
    "vector-length" => length,
    "vector-ref" => (a::Vector{Any},b::RM_pointer)->a[b.p+1],
    "vector-set!" => (a::Vector{Any},b::RM_pointer,value)->a[b.p+1]=value,
    "make-vector" => (a::Int64)->Vector{Any}(undef,a),
    "stop" => exit,
    "incr" => (a)->a+1,
    "decr" => (a)->a-1,
    "max" => max,
    "print" => printdlm,
    "newline" => ()->println(),
    "display" => print,
    "not" => ~,
    "error" => error,
    "and" => &,
    "or" => |,
    "make-null" => ()->nothing,
    "null?" => isnothing,
    "symbol?" => (a)->isa(a,String),
    "number?" => (a)->isa(a,Real),
    "apply-primitive" => apply_primitive
  )
  vt = Dict{String,Any}()
  m.var_table = vt
  for itm in ["the-cars", "the-cdrs", "free", "a", "b", "c", "p-1", "p-2", "p-val", "p-cont", "continue", "temp", "temp-2", "null", "bh", "gc-buffer", "gc-temp", "gc-scan", "gc-root", "gc-cont", "new-cars", "new-cdrs", "gc-margin", "the-stack", "stack-cont", "stack-io", "stack-depth", "max-stack-depth", "exp", "env", "val", "program", "proc", "argl", "unev", "global", "lib-1", "lib-2", "lib-3", "lib-val"]
    vt[itm] = false
  end
  vt["the-cars"] = Vector{Any}(undef,max_mem_size)
  vt["the-cdrs"] = Vector{Any}(undef,max_mem_size)
  vt["new-cars"] = Vector{Any}(undef,max_mem_size)
  vt["new-cdrs"] = Vector{Any}(undef,max_mem_size)
  vt["p-cont"] = "end"
  vt["the-stack"] = nothing
  vt["bh"] = BH()
  vt["free"] = RM_pointer(0)
  vt["null"] = nothing
  vt["gc-margin"] = 21
  vt["program"] = load_program(m,lisp)
  return m
end

function cons(a,b,m)
  m.var_table["the-cars"][m.var_table["free"].p+1] = a
  m.var_table["the-cdrs"][m.var_table["free"].p+1] = b
  q = m.var_table["free"]
  m.var_table["free"] = RM_pointer(m.var_table["free"].p+1)
  return q
end

function load_program(m::register_machine,lisp)
  if lisp isa Vector
    if length(lisp) > 0
      cons(load_program(m,lisp[begin]),load_program(m,lisp[begin+1:end]),m)
    else
      return nothing
    end
  else
    lisp
  end
end

function run_code!(m::register_machine)
  t = @elapsed while m.pointer in eachindex(m.code)
    run_iteration!(m)
  end
  println("Ran $(m.instr_count) instructions in $t seconds ($(round(m.instr_count/t, digits=2)) / s)")
end

#(@main)(ARGS)begin
begin
  p_table = Dict{String,Function}(
    "+" => +,
    "-" => -,
    "*" => *,
    "print" => printdlm,
    "=" => (a,b)->a==b ? "true-object" : "false-object"
  )

  codefile = ARGS[1]
  lispfile = ARGS[2]
  max_mem_size = 50000

  delay = @elapsed parsedcode = parseexpr(lowercase.(Vector{Char}(read(codefile))))[1][1]
  println("Parsed $codefile in $delay seconds.")

  delay = @elapsed parsedlisp = parseexpr(lowercase.(Vector{Char}(read(lispfile))))[1][1]
  println("Parsed $lispfile in $delay seconds.")

  run_code!(setup_machine!(make_machine(postparse(parsedcode,1)),parsedlisp))
end