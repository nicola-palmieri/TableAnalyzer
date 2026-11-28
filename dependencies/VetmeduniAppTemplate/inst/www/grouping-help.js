(function () {
  'use strict';
  document.addEventListener('click', function (event) {
    const close = event.target.closest('[data-grouping-help-close]');
    if (close) {
      event.preventDefault();
      const dialog = close.closest('dialog');
      if (dialog && dialog.open) dialog.close();
      return;
    }
    const trigger = event.target.closest('[data-grouping-help]');
    if (!trigger) return;
    const dialog = document.getElementById(trigger.dataset.groupingHelp);
    if (!dialog || dialog.open) return;
    dialog.addEventListener('close', function () { trigger.focus(); }, { once: true });
    dialog.showModal();
  });
}());
