# GLOSSARY.md Format

A glossary holds the project's settled vocabulary and nothing else: no implementation notes, no history.

```markdown
# Ordering Glossary

Terms for order intake and fulfilment in the shop backend.

## Language

**Order**
A customer's confirmed request for one or more **Line Items**, priced at confirmation.
_Avoid_: purchase, basket

**Line Item**
One product and quantity within an **Order**.
_Avoid_: order line, entry
```

- One term per concept; rejected synonyms go under `_Avoid_`.
- A definition is one or two sentences saying what the thing is, not what it does.
- Bold other glossary terms inside a definition.
- Include only terms specific to this project, not general programming concepts.
- Group terms under `###` subheadings once natural clusters appear.
- When a term changes, rewrite its entry; git keeps the history.
