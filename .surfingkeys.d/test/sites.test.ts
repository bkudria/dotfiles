import { matchesHostname } from '../src/sites';

describe('matchesHostname', () => {
  it('matches a site with a single domain', () => {
    const site = { domain: 'example.com' };
    expect(matchesHostname(site, 'example.com')).toBe(true);
    expect(matchesHostname(site, 'www.example.com')).toBe(false);
  });

  it('matches any domain of a site with several', () => {
    const site = { domain: ['a.example', 'b.example'] };
    expect(matchesHostname(site, 'a.example')).toBe(true);
    expect(matchesHostname(site, 'b.example')).toBe(true);
    expect(matchesHostname(site, 'c.example')).toBe(false);
  });
});
