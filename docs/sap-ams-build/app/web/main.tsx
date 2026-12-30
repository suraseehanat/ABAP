import '@fontsource/sarabun/thai-400.css';
import '@fontsource/sarabun/latin-400.css';
import '@ui5/webcomponents-react/dist/Assets.js';
import { setLanguage } from '@ui5/webcomponents-base/dist/config/Language.js';
import { ThemeProvider } from '@ui5/webcomponents-react/ThemeProvider';
import { createRoot } from 'react-dom/client';
import { App } from './App.tsx';
import './app.css';

await setLanguage('th');
createRoot(document.getElementById('root')!).render(<ThemeProvider><App /></ThemeProvider>);
