export function targetEventValue(event) {
  return event.target.value;
}

export function _arraySwap(fst, snd, arr) {
    let result = [...arr]
    if(fst == snd 
        || (fst > arr.length && snd > arr.length) 
        || (fst < 0 && snd < 0)
        || (fst > arr.length && snd < 0)
        || (fst < 0 && snd > arr.length)) {
        return result;
    } else if (snd > fst) {
        return _arraySwap(snd, fst, arr);
    } else if (fst > arr.length) { //fst is greater than snd
        result = result.slice(0, snd).concat(result.slice(snd + 1, result.length));
        result.push(arr[snd]);
        return result;
    } else if (snd < 0) {
        result = [null].concat(result.slice(0, fst).concat(result.slice(fst + 1, result.length)));
        result[0] = arr[fst]
        return result;
    } else  {
        result[fst] = arr[snd];
        result[snd] = arr[fst];
        return result;
    }
}

export function _addMaterialIcons(string) {
    return function() {
        let link = document.getElementById("material");
        link.href = "https://fonts.googleapis.com/css2?family=Material+Symbols+Outlined:opsz,wght,FILL,GRAD@24,400,0,0&icon_names=" + string;
    } 
}

export function isBodyActive() {
    return "BODY" === document.activeElement.tagName;
}

//thanks chatgpt
export function isMac() {
    if (navigator.userAgentData && navigator.userAgentData.platform) {
        return navigator.userAgentData.platform === 'macOS';
    } else { 
        return navigator.userAgent.includes('Mac');
    }
}

export function value(element) {
    return element.value ?? "";
}
