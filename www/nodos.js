function elegir(e) {
  const nodo = e.target.closest(".nodo");
  if (!nodo || (e.type === "keydown" && !["Enter"," "].includes(e.key))) return;
  e.preventDefault();
  Shiny.setInputValue("nodo", nodo.dataset.id, {priority:"event"});
}
document.addEventListener("click", elegir);
document.addEventListener("keydown", elegir);

