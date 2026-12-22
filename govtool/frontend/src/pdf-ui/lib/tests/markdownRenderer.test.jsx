import { describe, expect, it } from 'vitest';
import { fireEvent, render, screen } from '@testing-library/react';
import '@/i18n';
import MarkdownTypography from '../markdownRenderer';

const renderMarkdown = (content) =>
    render(<MarkdownTypography content={content} testId='markdown' />)
        .container;

describe('MarkdownTypography', () => {
    it('drops iframes and scripts from raw HTML', () => {
        const container = renderMarkdown(
            [
                'Before',
                '<iframe src="https://example.com"></iframe>',
                '<iframe srcdoc="<script>alert(1)</script>"></iframe>',
                '<script>alert(1)</script>',
                'After',
            ].join('\n\n')
        );

        expect(container.querySelector('iframe')).toBeNull();
        expect(container.querySelector('script')).toBeNull();
        expect(container.textContent).toContain('Before');
        expect(container.textContent).toContain('After');
    });

    it('drops style tags, inline styles and unsafe attributes', () => {
        const container = renderMarkdown(
            [
                '<style>.injected { display: none; }</style>',
                '<div style="position:fixed;inset:0">overlay</div>',
                '<img src="https://example.com/a.png" onerror="alert(1)">',
                '<a href="javascript:alert(1)">link</a>',
            ].join('\n\n')
        );

        const injectedStyle = [...document.querySelectorAll('style')].some(
            (node) => node.textContent.includes('.injected')
        );
        expect(injectedStyle).toBe(false);
        expect(container.querySelector('div[style*="fixed"]')).toBeNull();
        expect(container).toHaveTextContent('overlay');
        expect(container.querySelector('img[onerror]')).toBeNull();
        expect(container.querySelector('a[href^="javascript"]')).toBeNull();
    });

    it('keeps the formatting tags added by preprocessing', () => {
        const container = renderMarkdown(
            ['==marked==', '++inserted++', '19^th^', 'H~2~O', '~~gone~~'].join(
                '\n\n'
            )
        );

        expect(container.querySelector('mark')).toHaveTextContent('marked');
        expect(container.querySelector('ins')).toHaveTextContent('inserted');
        expect(container.querySelector('sup')).toHaveTextContent('th');
        expect(container.querySelector('sub')).toHaveTextContent('2');
        expect(container.querySelector('del')).toHaveTextContent('gone');
    });

    it('loads an image only when asked, a linked one included', () => {
        const container = renderMarkdown(
            [
                '![chart](https://img.example/chart.png)',
                '<img src="https://img.example/raw.png" alt="raw">',
                '[![logo](https://img.example/logo.png)](https://site.example)',
            ].join('\n\n')
        );

        expect(container.querySelector('img')).toBeNull();
        expect(container.querySelector('a button')).toBeNull();
        const buttons = screen.getAllByTestId('markdown-image-button');
        expect(buttons).toHaveLength(3);
        buttons.forEach((button) => fireEvent.click(button));
        expect(
            [...container.querySelectorAll('img')].map((img) => img.getAttribute('src'))
        ).toEqual([
            'https://img.example/chart.png',
            'https://img.example/raw.png',
            'https://img.example/logo.png',
        ]);
        expect(container.querySelector('a img').closest('a')).toHaveAttribute(
            'href',
            'https://site.example/'
        );
    });

    it('keeps an image loaded when the page renders again', () => {
        const element = (
            <MarkdownTypography
                content='![kept](https://img.example/kept.png)'
                testId='markdown'
            />
        );
        const { container, rerender } = render(element);
        fireEvent.click(screen.getByTestId('markdown-image-button'));
        rerender(
            <MarkdownTypography
                content='![kept](https://img.example/kept.png)'
                testId='markdown'
            />
        );
        expect(container.querySelector('img')).not.toBeNull();
    });

    it('loads a pressed image only from the host its button named', () => {
        const container = renderMarkdown(
            '<picture><source srcset="https://tracker.example/p.png"><img src="https://img.example/picture.png" alt="chart"></picture>'
        );
        fireEvent.click(screen.getByTestId('markdown-image-button'));
        expect(container.querySelector('img')).toHaveAttribute(
            'src',
            'https://img.example/picture.png'
        );
        expect(container.querySelector('source')).toBeNull();
    });

    it('leaves single dollar signs as text', () => {
        const container = renderMarkdown(
            'Budget of $500,000 now and $250,000 later'
        );

        expect(container.querySelector('math')).toBeNull();
        expect(container).toHaveTextContent(
            'Budget of $500,000 now and $250,000 later'
        );
    });

    it('still renders math and code blocks', () => {
        const container = renderMarkdown(
            [
                'Inline $$\\frac{a}{b}$$',
                '$$\n\\sqrt{x}\n$$',
                '```js\nconst a = 1;\n```',
            ].join('\n\n')
        );

        const annotations = [
            ...container.querySelectorAll('math annotation'),
        ].map((node) => node.textContent);
        expect(annotations).toEqual(['\\frac{a}{b}', '\\sqrt{x}']);
        expect(container.querySelector('math[display="block"]')).not.toBeNull();
        expect(container.querySelector('code.language-js')).not.toBeNull();
    });
});
