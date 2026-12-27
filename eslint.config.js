import js from '@eslint/js';
import tseslint from 'typescript-eslint';
import reactHooks from 'eslint-plugin-react-hooks';

export default tseslint.config(
  {
    ignores: [
      'docs/**',
      'public/**',
      'node_modules/**',
      'learning/**',
      'site-assets/**',
      'includes/**',
      'tests/**',
      'scripts/**',
      'src/**/*.html',
      'data/**',
    ],
  },
  js.configs.recommended,
  ...tseslint.configs.recommended,
  {
    files: ['src/**/*.{ts,tsx}', 'app/**/*.{ts,tsx}', 'vite.config.ts', 'vitest.config.ts'],
    plugins: {
      'react-hooks': reactHooks,
    },
    rules: {
      ...reactHooks.configs.recommended.rules,
      'no-eval': 'error',
      'no-implied-eval': 'error',
      'no-new-func': 'error',
      'no-script-url': 'error',
      'no-irregular-whitespace': ['error', { skipStrings: true, skipTemplates: true, skipJSXText: true }],
      'no-restricted-syntax': [
        'error',
        {
          selector: 'JSXAttribute[name.name="dangerouslySetInnerHTML"]',
          message: 'dangerouslySetInnerHTML is forbidden; render safe JSX instead.',
        },
        {
          selector: 'MemberExpression[property.name="innerHTML"]',
          message: 'innerHTML assignment/read is forbidden; use React JSX or textContent.',
        },
        {
          selector: 'MemberExpression[property.name="outerHTML"]',
          message: 'outerHTML is forbidden.',
        },
        {
          selector: 'MemberExpression[property.name="insertAdjacentHTML"]',
          message: 'insertAdjacentHTML is forbidden.',
        },
      ],
      '@typescript-eslint/no-unused-vars': [
        'error',
        { argsIgnorePattern: '^_', varsIgnorePattern: '^_' },
      ],
    },
  }
);
