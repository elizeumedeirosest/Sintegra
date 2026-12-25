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
