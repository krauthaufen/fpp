// the library's JavaScript: implements Shout.shoutJs. A RELATIVE import
// (must travel in the package) and an ASSET read before the program starts.
import { upper } from './util/upper.mjs';

let suffix = '(no init)';

export async function fppInit(ctx) {
  suffix = (await (await fetch(ctx.asset('suffix.txt'))).text()).trim();
}

export const fppJsx = {
  shoutJs: (s) => upper(s) + suffix,
};
