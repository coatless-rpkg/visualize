// Number boxes with a slider. The box holds the value that R sees.
(function () {
  const boxOf = slider => document.getElementById(slider.dataset.for);
  const sliderOf = box => document.querySelector(`input[type="range"][data-for="${CSS.escape(box.id)}"]`);

  // One position is on its way to R at a time. While R draws, only the newest
  // one is kept, so graphs never queue up, however fast the slider moves.
  const waiting = new Set();
  let answerPending = false;
  let timer;
  const send = box => {
    answerPending = true;
    // A number that R already has is not sent, so no answer would come.
    timer = setTimeout(next, 500);
    $(box).trigger('change');
  };
  const next = () => {
    clearTimeout(timer);
    answerPending = false;
    const [box] = waiting;
    if (waiting.delete(box)) send(box);
  };
  $(document).on('input', 'input[type="range"][data-for]', function () {
    const box = boxOf(this);
    box.value = this.value;
    if (answerPending) waiting.add(box);
    else send(box);
  });
  $(document).on('shiny:busy', () => clearTimeout(timer));
  $(document).on('shiny:idle', next);

  // Numbers that are typed, or set by R, move the slider. It makes room for
  // numbers beyond its ends.
  $(document).on('input change', 'input[type="number"]', function () {
    const slider = sliderOf(this);
    const value = parseFloat(this.value);
    if (!slider || isNaN(value) || slider.matches(':active')) return;
    if (slider.dataset.grows) {
      if (value > slider.max) slider.max = 2 * value;
      if (value < slider.min && value < 0) slider.min = 2 * value;
    }
    slider.value = value;
  });

  Shiny.addCustomMessageHandler('slider-range', function (range) {
    range.ids.forEach(function (id) {
      const box = document.getElementById(id);
      const slider = box && sliderOf(box);
      if (!slider) return;
      box.step = range.step;
      Object.assign(slider, { min: range.min, max: range.max, step: range.step });
      slider.value = box.value;
    });
  });

  // Copy buttons.
  $(document).on('click', 'button[data-copy]', async function () {
    const code = document.getElementById(this.dataset.copy);
    try {
      await navigator.clipboard.writeText(code.innerText);
      this.textContent = 'Copied';
    } catch (error) {
      // Not allowed here, so select the code for people to copy it themselves.
      window.getSelection().selectAllChildren(code);
      this.textContent = 'Selected';
    }
    setTimeout(() => { this.textContent = 'Copy'; }, 2000);
  });
})();
