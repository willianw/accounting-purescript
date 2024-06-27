import { readPoint, tJS } from './output/Obj/index.js';

// Assuming the compiled PureScript module is accessible here
const result = tJS({ x: 1, y: 2 });
console.log(result); // Logs the result of the `t` function