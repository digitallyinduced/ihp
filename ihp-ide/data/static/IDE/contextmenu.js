var onClickHandler;
function showContextMenu(contextMenuId) {
    event.preventDefault();

    for (const element of document.querySelectorAll('.context-menu-open')) {
        element.classList.remove('context-menu-open');
    }

    if (onClickHandler) {
        document.removeEventListener('click', onClickHandler);
    }

var contextMenu = document.getElementById(contextMenuId);
contextMenu.style.left = String(event.pageX) + 'px';

contextMenu.classList.add('context-menu-open');

const menuHeight = contextMenu.getBoundingClientRect().height;
const menuTop = event.clientY + menuHeight > window.innerHeight
    ? Math.max(0, event.clientY - menuHeight)
    : event.clientY;

contextMenu.style.top = String(menuTop) + 'px';

    onClickHandler = () => {
        contextMenu.classList.remove('context-menu-open');
        document.removeEventListener('click', onClickHandler);
    }

    document.addEventListener('click', onClickHandler);
}
