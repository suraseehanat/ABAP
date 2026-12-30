// npm run demo: AMS with the sample company. Without AMS_SCENE the story stands at its first morning.
process.env.AMS_SCENE ??= 'golive';
import('./index.ts');
