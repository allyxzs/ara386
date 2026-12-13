// Executor mínimo: importa o JavaScript compilado pelo purs
// (output/Main/index.js) e chama main(). Os argumentos da CLI são
// lidos pelo núcleo via process.argv (FFI em src/Main.js).
import { main } from "../output/Main/index.js";

main();
