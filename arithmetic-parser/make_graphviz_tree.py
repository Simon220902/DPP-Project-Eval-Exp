import numpy as np
import futhark_data
import sys
import subprocess
import argparse
# Full usage:
# > echo "1+2+3+4+[5+6+[7+8]+9]" | python3.11 make_futhark_string_dataset.py | ./paper_grammar -e parse_to_primitive | python3.11 make_graphviz_tree.py example.dot "1+2+3+4+[5+6+[7+8]+9]"
# > dot -Tsvg example.dot > example.svg

def string_to_u8array(s):
  return futhark_data.dumpb(np.array(list(map(np.uint8, map(ord, s)))))

def get_terminal(string, start_end):
  (start, end) = start_end
  if start == -1 and end == -1:
    return None
  else:
    return string[start:end]

def make_node(t):
  (idx, p_or_t, node_id, maybe_terminal) = t
  if p_or_t == 0:
    label_value = f"P{node_id}"
    fillcolor = "#dbeafe"
  else:
    label_value = f"'{maybe_terminal}'"
    fillcolor = "#fde68a"
  return f'  N{idx} [label="{idx} : {label_value}", fillcolor="{fillcolor}"];'

def make_edge(t):
  (idx, p_idx) = t
  return f"  N{idx} -> N{p_idx};"

def make_graphviz(input_string, paren_idxs, p_or_ts, ptids, starts, ends):
  assert(len(paren_idxs) == len(p_or_ts) and len(p_or_ts) == len(starts) and len(starts) == len(ends))
  maybe_terminals = map(lambda s_t: get_terminal(input_string, s_t), zip(starts, ends))
  nodes = "\n".join(map(make_node, zip(range(0, len(p_or_ts)), p_or_ts, ptids, maybe_terminals)))
  edges = "\n".join(map(make_edge, zip(range(0, len(p_or_ts)), paren_idxs)))

  preamble = "digraph G {\n  rankdir=BT;\n  node [shape=circle, style=filled, fontname=\"Helvetica\"];\n"
  postamble = "}\n"
  return f"{preamble}\n{nodes}\n\n{edges}\n{postamble}"

def main():
  parser = argparse.ArgumentParser()
  parser.add_argument("exp", help="Expression to parse and write tree")
  parser.add_argument("--output", help="Output file path")
  args = parser.parse_args()

  arr = string_to_u8array(args.exp)
  p = subprocess.run(["./arithmetic_program", "-e", "parse_to_primitive"], input=arr, stdout=subprocess.PIPE)

  in_data = p.stdout.decode('utf-8')
  (paren_idxs, p_or_ts, ptids, starts, ends) = futhark_data.loads(in_data)
  
  with open(args.output + '.dot', "w", encoding="utf-8") as f:
    f.write(make_graphviz(args.exp, paren_idxs, p_or_ts, ptids, starts, ends))

  p = subprocess.run(['dot', '-Tsvg', args.output + '.dot'], stdout=subprocess.PIPE)
  with open(args.output + '.svg', 'w', encoding='utf-8') as f:
    f.write(p.stdout.decode('utf-8'))

if __name__ == "__main__":
    main()
