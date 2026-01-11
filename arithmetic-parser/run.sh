#!/bin/bash

# Create a new virtual environment if it doesn't exist
if [ ! -d "venv" ]; then
    python3 -m venv venv
    source venv/bin/activate
    pip install numpy graphviz futhark_data
else
    # Activate the existing virtual environment
    source venv/bin/activate
fi

python3 make_graphviz_tree.py "$1" --output $2