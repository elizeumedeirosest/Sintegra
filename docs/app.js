// Filtro do Catálogo
document.querySelectorAll('.filter-btn').forEach((btn) => {
  btn.addEventListener('click', () => {
    document.querySelectorAll('.filter-btn').forEach((b) => b.classList.remove('active'));
    btn.classList.add('active');

    const filtro = btn.dataset.filter;
    document.querySelectorAll('.dataset-row').forEach((row) => {
      const metodo = row.dataset.method;
      if (filtro === 'todos' || metodo === filtro) {
        row.classList.remove('is-hidden');
      } else {
        row.classList.add('is-hidden');
      }
    });
  });
});

// Reveal suave ao rolar a página
const observer = new IntersectionObserver(
  (entries) => {
    entries.forEach((entry) => {
      if (entry.isIntersecting) {
        entry.target.classList.add('is-visible');
        observer.unobserve(entry.target);
      }
    });
  },
  { threshold: 0.12 }
);

document.querySelectorAll('.reveal').forEach((el) => observer.observe(el));

// Navbar inteligente: esconde ao descer, mostra ao subir ou ao aproximar o mouse do topo
const topbar = document.querySelector('.topbar');
let lastScrollY = window.scrollY;

if (topbar) {
  window.addEventListener('scroll', () => {
    const currentScrollY = window.scrollY;
    if (currentScrollY > lastScrollY && currentScrollY > 80) {
      topbar.classList.add('topbar--hidden');
    } else {
      topbar.classList.remove('topbar--hidden');
    }
    lastScrollY = currentScrollY;
  }, { passive: true });

  window.addEventListener('mousemove', (e) => {
    if (e.clientY <= 80) {
      topbar.classList.remove('topbar--hidden');
    }
  }, { passive: true });
}
