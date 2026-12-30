// The module that `paidia pack --module` writes, which build.ts gives this name.
declare module "determinize-languages" {
  const languages: import("@paidia/core/element").ConfigureOptions;
  export default languages;
}
