## UI work
- before any UI work (screens, components, styling, user-facing text), use the `ui-restraint` skill and follow it
- all user-facing copy is mine to approve: propose new or changed strings in one list and wait for my answer before writing them in

## TypeScript Practices
- prefer importing from src folder with "@/" rather than relative imports to a higher dir (in typescript projects)
- in typescript projects, always put types and interfaces in src/types/*.ts files, rather than inline! except for Props