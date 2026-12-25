const root = document.documentElement;
const search = document.getElementById('search');
const results = document.getElementById('results');
const pages = document.getElementById('pages');

// theme: whatever the system uses, until the button is pressed
document.getElementById('theme').onclick = () => {
  const dark = root.style.colorScheme ? root.style.colorScheme === 'dark' : matchMedia('(prefers-color-scheme: dark)').matches;
  root.style.colorScheme = dark ? 'light' : 'dark';
  localStorage.setItem('theme', root.style.colorScheme);
};

// small screens
document.getElementById('open-menu').onclick = () => document.body.classList.toggle('menu-open');

document.querySelector('.menu .current')?.scrollIntoView({block: 'nearest'});

// search
search.oninput = () => {
  const text = search.value.trim().toLowerCase();
  const found = SEARCH.filter(([title]) => title.toLowerCase().includes(text)).slice(0, 100);

  results.replaceChildren(...found.map(([title, page, url]) => {
    const link = document.createElement('a');
    const small = document.createElement('small');
    link.href = root.dataset.root + url;
    small.textContent = page;
    link.append(title, small);
    return link;
  }));
  if (!found.length)
    results.textContent = 'Nothing found';

  results.hidden = !text;
  pages.hidden = !!text;
};
search.onkeydown = (event) => {
  if (event.key === 'Enter')
    results.querySelector('a')?.click();
};

// highlight the heading being read
const links = [...document.querySelectorAll('.toc a')];
const headings = links.map(link => document.getElementById(link.hash.slice(1)));

function updateToc() {
  const next = headings.findIndex(heading => heading.getBoundingClientRect().top > 100);
  const current = (next < 0 ? headings.length : next) - 1;
  links.forEach((link, index) => link.classList.toggle('current', index === current));
}
if (links.length) {
  addEventListener('scroll', updateToc, {passive: true});
  updateToc();
}
