// Every module lists its own routes. Here they come together, for the program and for the tests.
import { routes as auth } from './auth.ts';
import { routes as codes } from './codes.ts';
import { routes as conflicts } from './conflicts.ts';
import { routes as count } from './count.ts';
import { routes as items } from './items.ts';
import { routes as labels } from './labels.ts';
import { routes as outbox } from './outbox.ts';
import { routes as requests } from './requests.ts';
import { routes as sync } from './sync.ts';
import { routes as values } from './values.ts';

export const routes = [auth, items, requests, labels, count, sync, codes, values, outbox, conflicts].flat();
