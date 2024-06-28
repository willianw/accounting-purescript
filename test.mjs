import { makeViewTest } from './output/Accounting.Serializer/index.js';
import { summarizeCashFlowTest } from './output/Accounting.CashFlow/index.js';

// Assuming the compiled PureScript module is accessible here
const result = makeViewTest({ x: 1, y: 2 });
console.log(result); // Logs the result of the `t` function


console.log(summarizeCashFlowTest);