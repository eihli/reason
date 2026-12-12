# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

This is a neural network-guided constraint logic programming system for program synthesis. It combines miniKanren (relational programming in Racket) with neural networks (in Python) to intelligently guide the search through constraint spaces.

## Architecture

The project has two main components that communicate via ZeroMQ:
- **Racket Server** (`reason/racket/`): Implements miniKanren constraint logic engine
- **Python Client** (`reason/python/`): Neural network that guides the search process

## Common Development Commands

```bash
# Install Python dependencies
poetry install

# Start both servers (required for full functionality)
poetry run reason-start

# Start only Python server
poetry run reason-python

# Start only Racket server  
poetry run reason-racket

# Run Python tests
python -m unittest reason.python.test_server

# Build literate programming documentation
# (Not under active development)
cd lit && make index.html
```

## Key Files and Their Purposes

### Python Components
- `reason/python/server.py`: Neural network model and training logic
- `reason/python/problems.py`: Constraint problem definitions (AppendoProblem, EvaloProblem)
- `reason/python/trainer.py`: Reinforcement learning training loop
- `reason/interop/process.py`: ZeroMQ communication with Racket

### Racket Components
- `reason/racket/main.rkt`: Entry point and ZeroMQ server
- `reason/racket/microk-fo.rkt`: First-order miniKanren implementation
- `reason/racket/evalo.rkt`: Expression evaluation constraints
- `reason/racket/datagen.rkt`: Data generation utilities

## Development Notes

1. The system uses ZeroMQ for inter-process communication (Racket server on `tcp://127.0.0.1:5555`)
2. Messages are JSON-encoded with specific formats for queries and responses
3. The neural network uses a GRU architecture with attention mechanism
4. Training uses reinforcement learning with experience replay
5. The project uses literate programming with srcweave for documentation
