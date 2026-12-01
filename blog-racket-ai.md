# Practical AI in Racket: A Book of Working Examples

Mark Watson's **Practical Artificial Intelligence Development With Racket** is a cookbook of short, runnable AI programs in a Lisp language that ships with an IDE, a deep standard library, and a friendly package universe. Every chapter is backed by real code you can run, read, and modify.

- **Read it free online:** [https://leanpub.com/read/racket-ai](https://leanpub.com/read/racket-ai)
- **Buy it (supports the author, gets all eBook formats):** [https://leanpub.com/racket-ai](https://leanpub.com/racket-ai)
- **Source code and manuscript files:** [https://github.com/mark-watson/Racket-AI-book](https://github.com/mark-watson/Racket-AI-book)

It is a *live book*: no second edition, just continuous updates to the online copy, the eBooks, and the repository. The manuscript is Creative Commons; the example code is Apache 2 (one directory, `coding-agent-harness`, is AGPL-3.0).

Getting started takes three commands and no API key:

```bash
raco pkg install --auto http-easy html-parsing
cd source-code && make compile && make test
```

Twenty chapters, six parts: a Racket tutorial and datastores, web scraping and browser automation, large language models (from a from-scratch GPT to a full coding agent), deep learning and NLP, classic symbolic AI (OPS5 and Racklog), and a set of short projects including fourteen exact-arithmetic algorithms for pi and e.

## Three examples to try first

### 1. Build a GPT from scratch — in one file, no dependencies

Chapter 6 ports Andrej Karpathy's MicroGPT to Racket: an autograd engine built on a single `val` struct, RMSNorm, multi-head self-attention, a training loop, and a sampler. No PyTorch, no CUDA — just Racket and the chain rule.

Train it on 32,033 names for 1,000 steps in about **12 seconds** on a laptop, and it starts hallucinating plausible new ones:

```
step 1000/1000 | loss 2.3213
--- inference (new, hallucinated names) ---
sample 1: lereri
sample 3: eleni
sample 5: calina
sample 9: kanan
```

The loss starts at ~3.3 (what you get guessing uniformly among 27 characters) and falls to ~2. A `tests.rkt` compares every gradient from `back` against a numerical estimate, so when you add an operation like GELU for the practice problems, you know instantly whether your derivative is right.

*Code:* [`source-code/Karpathy_MicroGPT`](https://github.com/mark-watson/Racket-AI-book/tree/main/source-code/Karpathy_MicroGPT) · *Chapter:* [`manuscript/karpathy.md`](https://github.com/mark-watson/Racket-AI-book/blob/main/manuscript/karpathy.md)

### 2. Agentic RAG that knows when it doesn't know enough

Chapter 11 goes past ordinary retrieval-augmented generation. Four agents cooperate: a **query rewriter** splits a question into focused sub-queries, a **search fanout** embeds and searches several corpora, a **sufficiency checker** decides whether the retrieved chunks actually cover the question, and a **synthesis agent** writes the answer — looping back to rewrite and search again when context is missing, bounded to a configurable number of iterations so cost stays predictable.

Ask it "What is the current cost of lithium-ion battery storage per kilowatt-hour?" and you get a cited answer (*"under $140 per kilowatt-hour… down ~90% since 2010"*) plus a full trace of every agent's decision. A multi-hop question pulls facts from two different documents, citing each. Sixteen offline unit tests run with no network and no API key; model names are uniform `"provider/model"` addresses, so `#:model "openai/gpt-5-mini"` switches providers with no other code changes.

*Code:* [`source-code/RAG`](https://github.com/mark-watson/Racket-AI-book/tree/main/source-code/RAG) · *Chapter:* [`manuscript/RAG.md`](https://github.com/mark-watson/Racket-AI-book/blob/main/manuscript/RAG.md)

### 3. OPS5: the classic production system, running again in Racket

Chapter 17 is a piece of Lisp history made usable: Mark Watson's 1980s Common Lisp OPS5, converted to Racket. Under the hood is the **Rete algorithm** — instead of re-testing every rule against every fact on every cycle (cost growing as rules × facts^conditions), it keeps partial matches in a network of alpha tests, beta joins, and negative nodes, and pushes each fact change through it incrementally. Rete is a beautiful piece of engineering, and this chapter is a worked example of bringing a large old Lisp program into a modern language.

Load `draw.ops`, type `(run)`, and the engine announces three-of-a-kind and pairs from four cards. Load `monkey.ops`, type `(make start 1)` then `(run)`, and watch a monkey reason its way to the bananas. A regression test replays both sessions and checks the output, so you can hack the engine with confidence.

*Code:* [`source-code/OPS5_in_Racket`](https://github.com/mark-watson/Racket-AI-book/tree/main/source-code/OPS5_in_Racket) · *Chapter:* [`manuscript/OPS5_in_Racket.md`](https://github.com/mark-watson/Racket-AI-book/blob/main/manuscript/OPS5_in_Racket.md)

## What else is inside

Uniform LLM APIs for Gemini, OpenAI, Anthropic, Mistral and local models · Ollama function calling · a complete coding agent with tools, edit approval, and web search · embeddings in SQLite · Malt deep learning from XOR to a two-tower recommender · category-theory deep learning · bandits, Q-learning, policy gradients, DQN · POS tagging and named-entity finding · the Knowledge Graph Navigator over DBpedia · Racklog logic programming solving the same problems as OPS5 · a from-scratch RDF datastore with SPARQL · web scraping and a Lightpanda browser client · fourteen classical algorithms for pi and e in exact arithmetic.

Chapters are mostly independent — read them in any order — except KGN (needs datastores + NLP), agentic RAG (needs embeddings), and Racklog (solves the same two problems as OPS5).

Pull requests fixing either the code or the manuscript are welcome. Start reading free, and buy a copy if the book earns its place on your shelf.

- **Free online:** [https://leanpub.com/read/racket-ai](https://leanpub.com/read/racket-ai)
- **Purchase:** [https://leanpub.com/racket-ai](https://leanpub.com/racket-ai)
- **GitHub (code + manuscript):** [https://github.com/mark-watson/Racket-AI-book](https://github.com/mark-watson/Racket-AI-book)
