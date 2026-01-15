import numpy as np
import futhark_data
import subprocess
import argparse
import graphviz
import sys

def string_to_u8array(s):
  return futhark_data.dumpb(np.array(list(map(np.uint8, map(ord, s)))))

def make_graphviz(input_string, parsed_data):
  dot = graphviz.Digraph('G', format='svg')
  dot.attr(rankdir='BT')
  dot.attr('node', shape='circle', style='filled', fontname='Helvetica')

  for idx, (p_idx, p_or_t, node_id, start, end) in enumerate(zip(*parsed_data)):
    # Get terminal substring if valid indices
    maybe_terminal = input_string[start:end] if start != -1 and end != -1 else '?'

    # Set label and color based on node type
    if p_or_t == 0:
      label_value = f"P{node_id}"
      fillcolor = "#dbeafe"
    else:
      label_value = f"'{maybe_terminal}'"
      if maybe_terminal == '+' or maybe_terminal == '*' or maybe_terminal == '/' or maybe_terminal == '-':
        fillcolor = "#a53d37"
      else:
        fillcolor = "#fde68a"

    dot.node(f'N{idx}', label=f'{idx} : {label_value}', fillcolor=fillcolor)
    dot.edge(f'N{idx}', f'N{p_idx}')

  return dot


def main():
  parser = argparse.ArgumentParser()
  parser.add_argument("exp", help="Expression to parse and write tree")
  parser.add_argument("--output", help="Output file path")
  args = parser.parse_args()
  if args.exp == '-':
    args.exp = sys.stdin.read()
  arr = string_to_u8array(args.exp)
  result = subprocess.run(["./arithmetic_program", "-e", "parse_to_primitive2"], input=arr, stdout=subprocess.PIPE, check=True)

  parsed_data = futhark_data.loads(result.stdout.decode('utf-8'))
  
  dot = make_graphviz(args.exp, parsed_data)
  dot.render(args.output, cleanup=True)

  print(f"Graph rendered to {args.output}.svg")

if __name__ == "__main__":
    main()
