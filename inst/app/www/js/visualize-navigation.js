// Native changes identify the user's choices. Shiny also notifies its own
// input binding when it updates a menu to reflect an arrow or a plot click.
document.addEventListener("change", event => {
  const menu = event.target;
  if (menu.matches(".vis-navigator select") && menu.value) {
    Shiny.setInputValue(menu.id + "_pick", menu.value, {priority: "event"});
  }
});
