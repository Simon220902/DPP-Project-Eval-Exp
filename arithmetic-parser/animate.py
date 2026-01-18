from manim import *
import ast

def parse_trace_tuple(trace_str):
    """Parse a single trace tuple."""
    try:
        trace_str = trace_str.replace('#L', '"L"').replace('#R', '"R"').replace('-f64.inf', "-123.0")
        parsed = ast.literal_eval(trace_str)
        
        if len(parsed) != 7:
            return None
        
        arg_arr, parents_arr, side_arr, val_arr, abcd_arr, label_arr, final_root = parsed
        
        return {
            'arg_arr': arg_arr,
            'parents_arr': parents_arr,
            'side_arr': side_arr,
            'val_arr': val_arr,
            'abcd_arr': abcd_arr,
            'label_arr': label_arr,
            'final_root': final_root
        }
    except Exception as e:
        print(f"Error parsing trace: {e}")
        return None

def parse_trace_file(filename):
    """Parse the trace file and return a list of states."""
    with open(filename, 'r') as f:
        content = f.read()
    
    traces = content.strip().split('trace:')[1:]
    # The first trace line contains the node type:
    # trace: [#num 1, #plus, #num 0, #plus, #num 0, #plus, #num 0, #mul, #num 0, #mul, #num 0, #mul, #num 0]
    # Parse this into a list strings translating num -> '?', plus -> '+', mul -> '*'
    node_type_trace = traces[0].strip()
    node_types = []
    if node_type_trace:
        node_type_trace = node_type_trace.strip('[]')
        for item in node_type_trace.split(','):
            item = item.strip()
            if item.startswith('#num'):
                node_types.append(item.split('#num ')[1])
            elif item.startswith('#plus'):
                node_types.append('+')
            elif item.startswith('#mul'):
                node_types.append('*')
            elif item.startswith('#sub'):
                node_types.append('-')
            elif item.startswith('#div'):
                node_types.append('/')
            else:
                assert False, "Unknown node type in trace."

    states = []
    
    for trace in traces[1:]:
        trace = trace.strip()
        if trace:
            state = parse_trace_tuple(trace)
            if state:
                states.append(state)
    
    return node_types, states

class TreeContractionAnimation(Scene):
    """Hierarchical tree visualization with animation."""
    
    def construct(self):
        node_types, states = parse_trace_file('trace')
        assert states, "No valid states found in trace file."

        nodes = list(range(len(states[0]['parents_arr'])))
        edge_states = [list(zip(range(len(state['parents_arr'])), state['parents_arr']))
                      for state in states]

        def get_labels(state, idx):
            if state['parents_arr'][idx] == -1 and state['val_arr'][idx] != -2147483648:
                # Disconnected node
                return VGroup(
                    Text("", font_size=14),
                    Text(f'{state['val_arr'][idx]:.2f}', font_size=12),
                    Text("", font_size=14),
                    Text("", font_size=14)
                )
            else:
                op = Text(node_types[idx], font_size=14)
                ll = Text(f'{state['label_arr'][2*idx]:.2f}', font_size=12) if state['arg_arr'][2*idx] == 0 else Text("", font_size=12)
                lr = Text(f'{state['label_arr'][2*idx+1]:.2f}', font_size=12) if state['arg_arr'][2*idx+1] == 0 else Text("", font_size=12)
                (a, b, c, d) = state['abcd_arr'][idx]
                ab = Text(f'({a:.1f}, {b:.1f}, {c:.1f}, {d:.1f})', font_size=10)
                return VGroup(ll, op, lr, ab)
        
        def update_label(node, parent_index, labels, new_labels):
            labels[0].become(new_labels[0])
            labels[0].move_to(node.get_center() + LEFT*0.45)
            labels[0].set_opacity(1.0 if parent_index != -1 else 0.2)
            
            labels[1].become(new_labels[1])
            labels[1].move_to(node.get_center())
            labels[1].set_opacity(1.0 if parent_index != -1 else node.get_stroke_opacity())
            
            labels[2].become(new_labels[2])
            labels[2].move_to(node.get_center() + RIGHT*0.45)
            labels[2].set_opacity(1.0 if parent_index != -1 else 0.2)
            
            labels[3].become(new_labels[3])
            labels[3].move_to(node.get_center() + UP*0.3)
            labels[3].set_opacity(1.0 if parent_index != -1 else 0.0)

        def position_nodes(state_idx, nodes_group_current, labels_group_current):
            nodes_group = nodes_group_current.copy()
            labels_group = labels_group_current.copy()
            
            # Build a proper topological ordering that handles multi-level trees
            # We need to ensure ALL ancestors are positioned before descendants
            parents_arr = states[state_idx]['parents_arr']
            
            def get_depth(node_idx):
                """Calculate the depth of a node in the tree"""
                parent = parents_arr[node_idx]
                if parent == -2 or parent == -1:
                    return 0
                else:
                    return 1 + get_depth(parent)
            
            # Sort by depth first (so all ancestors come before descendants), then by parent, then by index
            sorted_indices = sorted(range(len(nodes_group)), 
                                  key=lambda idx: (get_depth(idx), parents_arr[idx], idx))
        
            max_depth = max(get_depth(i) for i in range(len(nodes_group)))
            tree_height = max_depth * 1.25 + 1
            root_y_offset = UP * tree_height / 2 + DOWN
            
            root_count = sum(1 for p in parents_arr if p == -2)
            root_num = 0
            
            empty_count = sum(1 for p in parents_arr if p == -1)
            empty_num = 0

            # Position nodes in topological order
            for i in sorted_indices:
                node = nodes_group[i]
                parent_index = edge_states[state_idx][i][1]
                
                if parent_index == -2:
                    node.set_color(RED)
                    node.move_to(root_y_offset + 1.75*LEFT*root_num - 1.5*LEFT*root_count/2)
                    root_num += 1
                elif parent_index == -1:
                    node.move_to((6 - int(empty_num/8))*LEFT + UP*(empty_num % 8) - UP*min(3.5, empty_count/2))
                    empty_num += 1
                    node.set_opacity(0.2)
                    node.set_color(GRAY)
                else:
                    # Position below the parent node (parent is guaranteed to be positioned)
                    side = states[state_idx]['side_arr'][i]
                    offset = 1 * DOWN + 0.9 * (LEFT if side == "L" else RIGHT)
                    node.move_to(nodes_group[parent_index].get_center() + offset)
                
                # Update label text and position
                cur_labels = labels_group[i]
                new_labels = get_labels(states[state_idx], i)
                update_label(node, parent_index, cur_labels, new_labels)
            
            return nodes_group, labels_group
        
        def get_edges(state_idx, nodes_group_current, labels_group_current):
            labels_group = labels_group_current.copy()
            edges_group = VGroup()
            for start, end in edge_states[state_idx]:
                if end >= 0:  # Only create edges for valid parents
                    edge = Arrow(
                        nodes_group_current[start].get_center(), 
                        nodes_group_current[end].get_center(), 
                        color=YELLOW,
                        buff=0.2,
                        stroke_width=4,
                        tip_length=0.2,
                        max_tip_length_to_length_ratio=1.0,
                        max_stroke_width_to_length_ratio=100
                    )
                    edges_group.add(edge)
                    
                    cur_labels = labels_group[start]
                    new_labels = get_labels(states[state_idx], start)
                    update_label(nodes_group_current[start], end, cur_labels, new_labels)
                elif end == -1:
                    # Update labels for nodes that were raked
                    old_parent = edge_states[state_idx - 1][start][1]
                    if old_parent >= 0:
                        cur_labels = labels_group[start]
                        new_labels = get_labels(states[state_idx], start)
                        update_label(nodes_group_current[start], end, cur_labels, new_labels)

                        cur_labels = labels_group[old_parent]
                        new_labels = get_labels(states[state_idx], old_parent)
                        update_label(nodes_group_current[old_parent], 0, cur_labels, new_labels) # Hack: parent_index not used for end node
                    
            return edges_group, labels_group

        # Initial positioning
        nodes_group = VGroup(*[Circle(radius=0.2, color=BLUE) for _ in nodes])
        labels_group = VGroup(*[get_labels(states[0], i) for i in nodes])
        nodes_group, labels_group = position_nodes(0, nodes_group, labels_group)

        # Initial edges
        edges_group, labels_group = get_edges(0, nodes_group, labels_group)
        
        self.play(Create(nodes_group), Create(labels_group), Create(edges_group))
        self.wait(1)

        # Animate transitions between states
        for i in range(1, len(edge_states)):
            # Step 1: Move edges to new parent connections (nodes stay in current position)
            intermediate_edges_group, intermediate_labels = get_edges(i, nodes_group, labels_group)
            
            self.play(
                Transform(edges_group, intermediate_edges_group),
                Transform(labels_group, intermediate_labels)
            )
            self.wait(0.5)
            
            # Step 2: Move both nodes and edges to their final positions
            new_nodes_group, new_labels_group = position_nodes(i, nodes_group, labels_group)
            new_edges_group, new_labels_group = get_edges(i, new_nodes_group, new_labels_group)
            
            self.play(
                Transform(nodes_group, new_nodes_group),
                Transform(labels_group, new_labels_group),
                Transform(edges_group, new_edges_group)
            )
            self.wait(1)

        self.wait(1)


if __name__ == "__main__":
    print("Run with: manim -qm animate.py TreeContractionAnimation")
    print("For higher quality, use -qh instead of -qm.")
    print("Requires a 'trace' file to be present in cwd")
    print("Requires installing manim w/ pip and libpango1.0-dev w/ apt")
