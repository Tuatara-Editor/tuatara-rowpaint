window.tuataraManualText = {"01-what-rowpaint-is":" what rowpaint is the package that paints the lines of a file in colours of your own, as a reader marks a page. you give a line a text colour, a ground, or both, written as #rrggbb . the colours stay with the file: open it again tomorrow, or open a copy of it anywhere, and the same lines are painted. change the file in any way and its colours are gone, for it is no longer the file you painted. rowpaint works in any buffer that visits a file: a log, a csv, plain text, source code. it never changes the file, and painting writes nothing beside it. nothing is ever written in a directory set as evidence ( *evidence-directories* ), so such a directory stays exactly as it was.","01-what-rowpaint-is#keys":"1.1 keys every command is under c-c p , in every mode of a file's text: key what it does c-c p p paint the lines selected, or this line c-c p 1 to 9 paint them with a numbered pair of colours c-c p c clear the lines selected, or this line c-c p c take the colours off every line c-c p l list the painted lines, go to one c-c p m the manager: pairs, and every file with colours c-c p e copy the colours out to a file c-c p i read colours back from a file","02-painting-lines":" painting lines how to paint lines, take their colours off and find them again.","02-painting-lines#painting":"2.1 painting put the cursor on a line, or select some lines, and press c-c p p . tuatara asks for the text colour and then for the ground, each as #rrggbb , such as #ffffff for white or #aa0000 for a dark red. while you type, the echo area says how many digits are still to come, or that what you typed is not a colour. leave either answer empty to keep the colour the line has now: an empty text colour with a new ground repaints only the ground. the ground is carried to the edge of the window, so a painted line reads as a band across it. the colours stand over the colours of the file's syntax, and under the selection and the matches of a search, so those still show.","02-painting-lines#colours-that-are-hard-to-read":"2.2 colours that are hard to read when a text colour and its ground stand less than 3:1 apart in contrast, such as grey on grey, the echo area says so. the line is painted all the same: the colours are yours.","02-painting-lines#only-the-lines-you-can-see":"2.3 only the lines you can see painting and clearing act only on the lines shown. when a search filter hides some lines ( c-x / s in a log or a csv), or a fold hides them (an org heading folded, or a fold from a language server), a selection across them paints the lines you can see and leaves the hidden ones as they are. select lines 5 to 20 while a filter hides lines 10 to 12, paint them, and lines 5 to 9 and 13 to 20 are painted. clearing follows the same rule. in a narrowed buffer a selection cannot reach past the part shown, so nothing outside it is touched either.","02-painting-lines#clearing-and-listing":"2.4 clearing and listing c-c p c takes the colours off the selected lines, or the line the cursor is on. c-c p c takes them off every line of the file, after asking. c-c p l lists the painted lines with their numbers, their colours and the start of their text. ret on one goes to that line. a file of more than 2,000 painted lines lists the first 2,000, and the heading says how many there are in all. painting or clearing more than 10,000 lines at once, or listing that many, is done in the background, the letter p lit in the mode line meanwhile; the lines change colour once it is done, and the commands you give meanwhile follow in order.","02-painting-lines#when-nothing-is-painted-yet":"2.5 when nothing is painted yet the colours of a file are found by its sha-256 sum, so the file must be summed first. rowpaint does that by itself, in the background, only when the file may have colours: a file of colours lies beside it, colours are kept for a file of this path and size, or it was summed already in this session. any other file is summed the first time you use a rowpaint command on it: that command then says to wait, and you run it again once the sum is made. the letter p is lit in the mode line while a file is summed, and a large file takes a moment. until the sum is known no colours are shown. rowpaint paints only a buffer whose text is the file's own octets. a view made from a file (an office document's text, a pdf's pages), the hex view, and text decrypted from a file show no colours, and a command there says why. when another program has changed the file on disk since you opened it, the colours are not shown either, for the text you see is no longer the file. a buffer with changes you have not saved shows no colours, because its lines are no longer those of the file. save it, and the new file is summed: it has no colours of its own until you paint it.","03-where-the-colours-are-kept":" where the colours are kept where rowpaint looks for a file's colours, where it writes them, and how to carry them to another machine.","03-where-the-colours-are-kept#the-state-directory":"3.1 the state directory the colours of a file are kept for you alone in tuatara's state directory, under rowpaint/ , in a file named by the sha-256 sum of the file you painted. each change is a line added to that file, so two sessions painting at once lose nothing of each other's. a file that grows long is written again shorter now and then. painting writes there and nowhere else.","03-where-the-colours-are-kept#a-file-of-colours-beside-the-file":"3.2 a file of colours beside the file when the state directory has no colours for a file, rowpaint looks beside it for a file with the same name and .rowpaint after it: system.log.rowpaint beside system.log . it reads that file and never writes it. the first time you paint, its colours are copied into the state directory with your change, and from then on the state directory is where they come from. a file of colours comes from outside, so it is read as data only. nothing in it is run. it may hold at most 4 mib and 200,000 lines, it must be a plain file (a link to another file is never followed), and a file saved with carriage returns reads as well. a line that makes no sense is passed over and counted. a file of colours made for another version of the file is passed over. nor can such a file hide a line. a pair of colours from it whose text and ground stand less than 3:1 apart, such as dark grey on dark grey, keeps its ground, and its text is drawn in your theme's text or ground colour, whichever reads better on it, as the terminal draws a program's unreadable text. the echo area says, once, where the colours came from, how many lines they paint and how many pairs were made readable; c-c p l and the manager say it too. colours you paint yourself stay as you chose them, with only a warning when they are under 3:1. a file of colours from outside in more than 256 colours has each of them rounded to the nearest of 4,096, as the terminal rounds a program's colours, and the echo area says so. the difference cannot be seen, but such a file cannot fill the session with colours of its own. a file in fewer colours is shown exactly as written.","03-where-the-colours-are-kept#copying-out-and-reading-back":"3.3 copying out and reading back c-c p e writes the colours into a file of their own. it asks where in the minibuffer each time, and offers rowpaint/exports/ in the state directory first. a name already taken gets (2) and so on, and nothing is written over. you may write it beside the file, as name.rowpaint , where it is read as the file's colours when the state directory has none. nothing is written in a directory set as evidence ( *evidence-directories* ), the place a link leads to included: that is refused and said. c-c p i reads such a file back. when there is a file of colours beside the file it is offered first. only a file of colours for this very file is taken: the sum in it must match. the lines it paints are painted, and the others keep their colours. pairs under 3:1 in it are made readable, as for a file beside the file. it is read in the background, after any painting you asked for before it, and painting you ask for meanwhile follows it.","03-where-the-colours-are-kept#the-files-format":"3.4 the file's format a file of colours is plain text: # tuatara-rowpaint 1 # sha256 9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08 # file system.log = 1 #ffffff #000000 + 12 #ffffff #aa0000 + 40 - #00aa00 after the first lines, each line is + , a line number counted from 1, the text colour and the ground, apart by tabs, with - for a colour left alone. a line - and a number takes the colours off that line. a line = and a digit from 1 to 9, then a text colour and a ground, gives the file a numbered pair of its own (chapter 4); = and the digit alone takes it away.","04-numbered-pairs-and-the-manager":" numbered pairs and the manager how to paint with one key, give a file pairs of its own, and look after every file whose colours are kept.","04-numbered-pairs-and-the-manager#painting-with-a-numbered-pair":"4.1 painting with a numbered pair c-c p 1 to c-c p 9 paint the selected lines, or the line the cursor is on, with a pair of colours numbered 1 to 9, without asking anything. as for c-c p p , only the lines shown are painted. as standard the pairs are: key text ground looks like c-c p 1 #ff0000 #000000 red on black c-c p 2 #000000 #ff0000 black on red c-c p 3 #ffff00 #000000 yellow on black c-c p 4 #000000 #ffd700 black on gold c-c p 5 #00ff00 #000000 green on black c-c p 6 #000000 #00e5ff black on cyan c-c p 7 #ffffff #0000cc white on blue c-c p 8 #ffffff #a000a0 white on purple c-c p 9 #000000 #c0c0c0 black on grey each pair stands at least 3:1 apart in contrast, and each has a ground of its own, so it shows on a light theme and a dark one. the command is rowpaint-paint-preset ; from m-x give it the digit as a count, as in c-u 3 m-x rowpaint-paint-preset . a digit with no pair says so and paints nothing.","04-numbered-pairs-and-the-manager#pairs-of-your-own":"4.2 pairs of your own the setting *rowpaint-presets* holds the pairs: a list of (digit text ground) , the digit from 1 to 9 and each colour written #rrggbb , or nil to leave that colour as the line has it. in the init file: (setf *rowpaint-presets* '((1 \"#ff0000\" \"#000000\") (2 \"#000000\" \"#ff0000\") (3 \"#ffffff\" nil))) a digit not in the list has no pair. a setting with a mistake in it (a colour not written #rrggbb , a digit outside 1 to 9 or given twice, a pair with no colour) is said when a pair would come from it, and nothing is painted with it.","04-numbered-pairs-and-the-manager#a-files-own-pairs":"4.3 a file's own pairs a file can have pairs of its own, which stand in for the setting's digit by digit, so that a case's colour code travels with its colours. they are kept with its colours: in the state directory, and in a file of colours copied out or put beside the file. a digit the file has no pair for uses the setting's.","04-numbered-pairs-and-the-manager#the-manager":"4.4 the manager c-c p m opens the manager. at the top are the file's nine pairs, one row each: a sample painted in the pair, its text colour and ground, where the pair comes from (this file, the file beside it, the setting, or none) and how many lines of the file it paints. on a row: key what it does c-c t give the pair a text colour of this file's own c-c g give it a ground of this file's own c-c b give it both c-c d take the file's own pair away: the setting's again each asks for a colour as c-c p p does, says when a pair is under 3:1, and writes to the state directory alone. under them is a section for each file whose colours the state directory keeps: its name, where it was last opened, its size, its painted lines and when its colours last changed, with its own pairs under it. on such a line: key what it does ret , c-c o open the file, where it was last opened c-c e copy its colours out to a file c-c k forget its colours, after asking a file with no painted lines and no pairs of its own is not listed, even when the state directory still holds its journal. the manager stays current while it is open: painting, clearing, reading colours in and its own keys draw it again in place, point on the same row. colours another session keeps show once r (or g r ) reads the state directory again.","05-every-command-and-setting":" every command and setting each command and setting of rowpaint, to look one up by name. the tables are made from the program each time this manual is made, so they never list a command or setting that rowpaint does not have. the first table has four columns. the first two are keys: the modal keys, which work only with modal editing on, and the non-modal keys, which work with it off too. a command with no key says m-x and its name in the second column, because you can only run it by its name. the third column is the name of the command and the fourth says what it does. to run a command by its name, press m-x , type a few letters of the name and press ret . to find a command from within the editor, press c-h f . to find the command that a key runs, press c-h k and then the key. the editor's own settings and commands are in chapters 21 and 22 of its manual. rowpaint has one setting, *rowpaint-presets* , the numbered pairs of chapter 4.","05-every-command-and-setting#every-command":"5.1 every command modal non-modal command what it does none c-c p c rowpaint-clear take away the colours of the lines the selection touches, or of the line point is on: only of the lines shown, those search filters or folds hide left as they are. none c-c p c rowpaint-clear-all take away the colours of every line of this file, after asking. none c-c p e rowpaint-export write the colours of this file's lines into a file of their own, asked for in the minibuffer (in rowpaint/exports/ of the state directory at first): a plain text file holding the file's sha-256 sum, a line for each of its own pairs of colours (m-x rowpaint-manager) and a line for each painted line, read back by m-x rowpaint-import; put beside the file as name.rowpaint, it is read as the file's colours when none are kept. none c-c p i rowpaint-import read a file of colours, written by m-x rowpaint-export or put beside the file as name.rowpaint (offered first when there is one), and paint this file's lines as it says, when it holds the colours of this very file: those it does not name stay as they are. none c-c p l rowpaint-list list the painted lines of this file, with their colours and their text, the first rowpaint-list-most of them when there are more; l on one goes to it. none c-c p m rowpaint-manager show the rowpaint manager for this file: its nine numbered pairs of colours, each with a sample, its colours, where it comes from and how many lines it paints, to give the file pairs of its own; and every file whose colours the state directory keeps, to open, copy out or forget. none c-c b rowpaint-manager-both give the pair on the current line a text colour and a ground of this file's own, each asked for as #rrggbb, one left empty to leave it out. none c-c d rowpaint-manager-drop take away this file's own pair on the current line, so that the setting's ( rowpaint-presets ) stands again. none c-c e rowpaint-manager-export write the colours of the file the current line is in into a file of their own, asked for in the minibuffer, as m-x rowpaint-export writes them. none c-c k rowpaint-manager-forget forget the colours of the file the current line is in, after asking: its journal in the state directory is deleted, and nothing else. none c-c g rowpaint-manager-ground give the pair on the current line a ground of this file's own, asked for as #rrggbb, its text colour as it is. none c-c o rowpaint-manager-open open the file the current line is in, where it was last opened, as any file is visited; whether it is still there is looked at in the background. none c-c t rowpaint-manager-text give the pair on the current line a text colour of this file's own, asked for as #rrggbb, its ground as it is. none c-c p p rowpaint-paint paint the lines the selection touches, or the line point is on, with a text colour and a ground of your own, each asked for as #rrggbb, either left empty to leave that colour as it was. none c-c p 1 , c-c p 2 , c-c p 3 rowpaint-paint-preset paint the lines the selection touches, or the line point is on, with the pair of colours of the digit that ran it: c-c p 1 to c-c p 9, or a count before m-x.","05-every-command-and-setting#every-setting":"5.2 every setting setting default values what it changes *rowpaint-presets* ((1 \"#ff0000\" \"#000000\") (2 \"#000000\" \"#... a list of (digit text ground), digit 1 to 9, text and ground #rrggbb or nil the numbered pairs of colours m-x rowpaint-paint-preset paints with, c-c p 1 to c-c p 9: a list of (digit text ground), digit from 1 to 9, text and ground each written #rrggbb, or nil to leave that colour as the line has it."};
// The manual's pages: filter the contents column to the headings whose title or
// text holds what is typed in its box, and change between light and dark
// colours (the choice kept in this browser for the next page). The entry for
// the part being read is marked as the page scrolls. The text of
// every section comes before this script, in window.tuataraManualText, made
// when the manual is built. Links are left alone. No address is ever loaded.
(function () {
  var root = document.documentElement;
  var key = "tuatara-manual-theme";
  var saved = null;
  try { saved = window.localStorage.getItem(key); } catch (e) { saved = null; }
  if (saved === "light" || saved === "dark") { root.setAttribute("data-theme", saved); }

  function dark() {
    var chosen = root.getAttribute("data-theme");
    if (chosen) { return chosen === "dark"; }
    return Boolean(window.matchMedia && window.matchMedia("(prefers-color-scheme: dark)").matches);
  }

  var button = document.querySelector("button.theme");
  if (button) {
    var label = function () {
      button.textContent = dark() ? "Light" : "Dark";
      button.setAttribute("aria-label", dark() ? "Use light colours" : "Use dark colours");
    };
    button.hidden = false;
    label();
    button.addEventListener("click", function () {
      var next = dark() ? "light" : "dark";
      root.setAttribute("data-theme", next);
      try { window.localStorage.setItem(key, next); } catch (e) { /* kept for this page only */ }
      label();
    });
  }

  var nav = document.querySelector("nav.toc");
  var box = nav && nav.querySelector("input");
  if (!box) { return; }
  var texts = window.tuataraManualText || {};

  // The key of a section in the text: a chapter's page name without its
  // ending, then # and the heading's id. On the page of every chapter the
  // links are "10-directories.html#marks", on the whole manual "#10-directories--marks".
  function keyOf(href) {
    var parts = /^#?([0-9]+-[^#.]*?)(?:\.html)?(?:(?:#|--)(.*))?$/.exec(href || "");
    if (!parts) { return null; }
    return parts[2] ? parts[1] + "#" + parts[2] : parts[1];
  }

  // Show ITEM when its title or text holds WORDS, or any entry under it does.
  function show(item, words) {
    var link = item.querySelector(":scope > a");
    var title = link ? link.textContent.toLowerCase() : "";
    var text = (link && texts[keyOf(link.getAttribute("href"))]) || "";
    var hit = words === "" || title.indexOf(words) !== -1 || text.indexOf(words) !== -1;
    item.querySelectorAll(":scope > ol > li").forEach(function (inner) {
      if (show(inner, words)) { hit = true; }
    });
    item.classList.toggle("hidden", !hit);
    return hit;
  }

  box.addEventListener("input", function () {
    var words = box.value.trim().toLowerCase().replace(/\s+/g, " ");
    nav.classList.toggle("filtering", words !== "");
    nav.querySelectorAll("ol.chapters > li").forEach(function (item) { show(item, words); });
  });

  // The entry of the column for the part being read is marked, following as
  // the page is scrolled: the last heading that has reached the middle of
  // the window, and the entries it is under, so a section folded out of sight
  // leaves the section holding it marked. On the whole manual, where no chapter is marked as the one
  // shown, its chapter is unfolded too.
  var whole = !nav.querySelector("li.here");
  var here = location.pathname;
  var marks = [];
  nav.querySelectorAll("ol.chapters a").forEach(function (link) {
    var url = new URL(link.href, location.href);
    if (url.pathname !== here) { return; }
    var target = url.hash ? document.getElementById(decodeURIComponent(url.hash.slice(1)))
                          : document.querySelector("main h1");
    if (target) { marks.push({ link: link, target: target, top: 0 }); }
  });
  if (marks.length === 0) { return; }
  var marked = null;

  function measure() {
    marks.forEach(function (mark) { mark.top = mark.target.getBoundingClientRect().top + window.scrollY; });
    marks.sort(function (a, b) { return a.top - b.top; });
  }

  // Mark or unmark the entry of MARK and every entry it is under.
  function light(mark, on) {
    for (var item = mark.link.closest("li"); item && nav.contains(item); item = item.parentElement.closest("li")) {
      item.querySelector(":scope > a").classList.toggle("in-view", on);
    }
  }

  // Keep LINK in view in whichever part of the column scrolls.
  function reveal(link) {
    [nav, nav.querySelector("ol.chapters")].forEach(function (box) {
      if (!box || box.scrollHeight <= box.clientHeight) { return; }
      var outer = box.getBoundingClientRect();
      var inner = link.getBoundingClientRect();
      if (inner.top < outer.top) { box.scrollTop -= outer.top - inner.top + 24; }
      else if (inner.bottom > outer.bottom) { box.scrollTop += inner.bottom - outer.bottom + 24; }
    });
  }

  // Mark the entry of the last heading at or above the middle of the
  // window, the first when none is: a search in the measured places, the
  // page changed only when the entry is another.
  function follow() {
    var line = window.scrollY + window.innerHeight / 2;
    var low = 0, high = marks.length - 1, found = marks[0];
    while (low <= high) {
      var middle = (low + high) >> 1;
      if (marks[middle].top <= line) { found = marks[middle]; low = middle + 1; } else { high = middle - 1; }
    }
    if (found === marked) { return; }
    if (marked) { light(marked, false); }
    marked = found;
    light(marked, true);
    if (whole) {
      var chapter = marked.link.closest("ol.chapters > li");
      nav.querySelectorAll("ol.chapters > li.here").forEach(function (item) {
        if (item !== chapter) { item.classList.remove("here"); }
      });
      if (chapter) { chapter.classList.add("here"); }
    }
    reveal(marked.link);
  }

  // Measure again when pictures have loaded or the window changed size.
  function again() {
    measure();
    if (marked) { light(marked, false); }
    marked = null;
    follow();
  }

  measure();
  follow();
  window.addEventListener("scroll", follow, { passive: true });
  window.addEventListener("resize", again);
  window.addEventListener("load", again);
}());
