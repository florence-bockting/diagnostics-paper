% predoc2cvdiag.cls
% Copy of predoc2.cls for the Quarto PDF render of cv_diagnostics.R.
% (No "_" in the name: Pandoc escapes it in \documentclass.)
% Source: ~/proj/ShareLaTeX/marginal-logo-cv/predoc2.cls (01.09.2022,
% Yann McLatchie).  Copied 2026-10-22.
% Plan: 2026-10-21_PLAN_pdf_rendering.md.  Changes from the source:
%   P13  natbib block removed (the document uses biblatex); etoolbox kept
%   P5   \runauthor{...} and \runtitle{...} take an argument; empty defaults
%   P1   amssymb marked as loaded (newtxmath gives the symbols; \Bbbk clash)
%   P2   lmodern marked as loaded (keeps Times from newtxtext)
%   P3   \KOMAoption defined as a no-op (Quarto template calls it)
%   P4   \th and \N set to \relax at \begin{document}, so that the
%        notebook \newcommand definitions are accepted
%   P8   float placement limits for top floats
% --- Class structure: identification part
% ---
\ProvidesClass{predoc2cvdiag}[2026/10/22 predoc2 copy for cv_diagnostics]
\NeedsTeXFormat{LaTeX2e}

% --- Class structure: declaration of options part
% ---
% This class extends the article class
% Read all the documentclass options; pass them to article,
% unless the file "<currentoption>.min" exists, then it is loaded
\DeclareOption*{\PassOptionsToClass{\CurrentOption}{article}}
\ProcessOptions*

% --- Class structure: execution of options part
% ---
\ProcessOptions \relax

% --- Class structure: declaration of options part
% ---
\LoadClass{article}

% Use custom fonts
\RequirePackage[utf8]{inputenc}
\RequirePackage{newtxtext} % times
\RequirePackage[scaled=.95]{cabin} % sans serif
\RequirePackage[varqu,varl]{inconsolata} % typewriter
\RequirePackage{amsmath,amsthm}
\RequirePackage[varg]{newtxmath}

% Finer resolution type
\RequirePackage{microtype}

% Section heads and title
\RequirePackage{titlesec}
\titleformat*{\section}{\Large\bfseries\sffamily}
\titleformat*{\subsection}{\large\bfseries\sffamily}
\titleformat*{\subsubsection}{\itshape\sffamily}
\titleformat*{\paragraph}{\bfseries\sffamily}

% make abstract title \sffamily
\RequirePackage[runin]{abstract}
\renewcommand\abstractnamefont{\bfseries\sffamily}
\abslabeldelim{.\,\,}

% Add keywords
\newenvironment{keywords}
{%
  \makeatletter
  \renewcommand\abstractnamefont{\itshape\mdseries\sffamily}
  \renewcommand\abstractname{Keywords}
  \abslabeldelim{:\,\,}
  \makeatother
  \abstract
}{%
  \endabstract\par
}

% Custom captions
\RequirePackage{caption}
\DeclareCaptionFormat{custom}
{%
    {\small\sffamily#1#2} {\small #3}
}
\DeclareCaptionLabelSeparator{custom}{.}
\captionsetup{format=custom, labelsep=custom}

% Page layout
\RequirePackage[
    a4paper,
    margin=1in,
    includehead,
    includefoot
]{geometry}

% Penalties
\widowpenalty=10000
\clubpenalty=10000

% Running header text (P5): \runauthor{...} and \runtitle{...}
\def\@runauthor{}
\def\@runtitle{}
\newcommand{\runauthor}[1]{\gdef\@runauthor{#1}}
\newcommand{\runtitle}[1]{\gdef\@runtitle{#1}}

% Headers and footers
\RequirePackage{fancyhdr}
\setlength{\headheight}{13.6pt}
% fancy head
\fancypagestyle{firstpage}{%
\fancyhf{} % clear all six fields
\renewcommand{\headrulewidth}{0pt}
\renewcommand{\footrulewidth}{0pt}
}
\fancypagestyle{followingpage}{%
\fancyhf{} % clear all six fields
\fancyhead[CO]{{\sffamily \mdseries \@runauthor}}
\fancyhead[CE]{{\sffamily \mdseries \@runtitle}}
\fancyfoot[CE,CO]{\sffamily \thepage}
\renewcommand{\headrulewidth}{0pt}
\renewcommand{\footrulewidth}{0pt}
}
\pagestyle{followingpage}
\AtBeginDocument{\thispagestyle{firstpage}}

%% Changeable parameters.
\newlength\aftertitskip   
\setlength\aftertitskip{0.3in plus 0.2in minus 0.2in}

% Author block
\RequirePackage{authblk}
\renewcommand{\Authfont}{\normalsize \sffamily}
\renewcommand{\Affilfont}{\small \itshape \rmfamily}
\setlength{\affilsep}{2pt}

% Title
\def\@maketitle{\vspace*{-0.5in}%
\vbox{\hsize\textwidth
%\linewidth\hsize \vskip 0.1in \toptitlebar \centering
\noindent{\raggedright\huge\bf\sffamily \@title\par}\vskip \aftertitskip
%\bottomtitlebar % \vskip 0.1in %  minus
{\large%
 \begin{flushleft}%
    \noindent \@author
 \end{flushleft}%
 \par}}}

% References: natbib block of the source removed (P13); biblatex is
% loaded by the Quarto template.
\RequirePackage{etoolbox}

% Hyperrefs
\RequirePackage[
    colorlinks=true,
    linkcolor=red,
    filecolor=black,
    citecolor=black,      
    urlcolor=black,
]{hyperref}
\renewcommand\UrlFont{\ttfamily}

% Mathematical environments
\newtheoremstyle{mathdoc}%                % Name
  {}%                                     % Space above
  {}%                                     % Space below
  {\itshape}%                             % Body font
  {}%                                     % Indent amount
  {\bfseries\sffamily}%                   % Theorem head font
  {.}%                                    % Punctuation after theorem head
  { }%                                    % Space after theorem head, ' ', or \newline
  {}%                                     % Theorem head spec (can be left empty, meaning `normal')
\theoremstyle{mathdoc}

% --- Changes for the Quarto template (cv_diagnostics) ---
% P1: newtxmath gives the AMS symbols; a later amssymb clashes (\Bbbk)
\@namedef{ver@amssymb.sty}{}
% P2: keep Times; the Quarto template loads lmodern
\@namedef{ver@lmodern.sty}{}
% P3: the Quarto template calls this KOMA-Script command
\providecommand{\KOMAoption}[2]{}
% P4: the notebook defines \th and \N with \newcommand.  A package loaded
% later sets \N in its \AtBeginDocument code, so use the last hook.
\AddToHook{begindocument/end}{\let\th\relax \let\N\relax}
% P8: allow tall top floats, so that they stay next to their text
\renewcommand{\topfraction}{0.9}
\renewcommand{\textfraction}{0.07}
\setcounter{topnumber}{2}
% P15: tables (Quarto writes \begin{table} without an option) at the top
% of a page or on a float page; float pages start at the top
\def\fps@table{tp}
\setlength\@fptop{0pt}
