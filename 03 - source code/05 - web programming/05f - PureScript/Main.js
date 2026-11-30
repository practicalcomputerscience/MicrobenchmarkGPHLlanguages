// used in random_bitstring_and_flexible_password_generator.purs
// 2026-11-26

import readlineSync from "readline-sync";

export const askLine = prompt => () =>
  readlineSync.question(prompt);
