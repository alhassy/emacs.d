(require 'eieio)
;; `my/read-daily-review-properties' drives its choice prompts through
;; `consult--read', and the reviews are the only consumer of consult ---so
;; both its install and its load live here, keeping WR.org self-contained.
;; A bare `(use-package consult :defer t)' merely *autoloads* it; that left
;; `consult--read' void when a review fired before any lazy trigger, aborting
;; the capture at the life-scores step.  We ensure-install via use-package,
;; then `require' it eagerly so the symbol is bound the moment wr.el loads.
(use-package consult) ;; `use-package-always-ensure' installs it if missing.
(require 'consult)

;; `lf-string'/`lf-define'/`lf-documentation' are load-bearing here (see
;; below), so ---as with consult--- load `lf' eagerly and from the local
;; checkout at ~/lf/, never the elpa build.  The elpa `lf-specify'
;; spliced a function's arglist verbatim after `&rest' and forwarded via
;; `(funcall orig-fun ,@args)', leaking an `&optional'/`&rest' marker
;; into evaluated position → `void: &optional' at call time for any
;; `lf-define'd function with an optional arg (e.g. the weekly-review
;; Gerrit fetch).  `~/lf' fixes this; `:load-path' sidesteps the stale
;; cached `.elc'.
(use-package lf :load-path "~/lf")
(require 'lf)

;; See https://alhassy.com/ElispCheatSheet/#org71dcb45 for info on “defstruct”
(cl-defstruct my/option
  "An option for use with my End of Day Review."
  label score description)

(defun assoc-by-label (options label)
  "Find the first `my/option' value in a list OPTIONS whose `my/option-label' is LABEL."
  (cl-find label options :key #'my/option-label :test #'string=))

(cl-defmethod pretty-print ((it my/option))
  (format "%d  --  %s  --  %s" (my/option-score it) (my/option-label it) (my/option-description it)))

(cl-defgeneric my-method (it)) ;; Need this to dispatch against primitive types, like “string” and “number”
(cl-defmethod  make-my/option-from-string ((it string))
  "Parse a “⟨score⟩ -- ⟨label⟩ -- ⟨description⟩” string into a `my/option' value."
  (-let [(score label description) (s-split "--"  it)]
    (make-my/option :score (string-to-number (s-trim score))
                    :label (s-trim label)
                    :description (s-trim description))))


(lf-documentation
 'my/daily-review-questionnaire
 'variable
 "
 Entries are of the form (headline . options)
 → HEADLINE is a string of the shape “⟨Org Property⟩:⟨Prompt⟩”.
 → OPTIONS are strings of the shape “⟨Numeric Score⟩ -- ⟨Label⟩ -- ⟨Note⟩”.
   ⇒ When omitted, we have an open-ended question.
   ⇒ If ⟨Label⟩ ends in “…”, then when it is chosen, a follow-up prompt starts to allow
     me to provide an alternate ⟨Note⟩ value. The entire option, including the new ⟨Note⟩,
    is then written as the value of ⟨Org Property⟩ in an Org heading.

A special entry is “ :random ”. All entries after it are considered optional
and 2 of them are randomly selected as part of the daily review.

😲 ⟨Org Property⟩ names need not be unique:
If there are multiple entries sharing the same Org Property name,
then only one of them is randomly selected in the questionnaire.

😲 Moreover, ⟨Org Property⟩ names may be space-separated strings:
Spaces are replaced with a visual space “␣”. It seems Org Property
syntax allows some Unicode to appear as part of the name; but not
the Unicode space “ ”. For example, the following runs with no problem:

   (org-set-property  \"look-ma-∀␣p∈People␣•␣∃q␣•␣q␣𝑳𝒪𝓋𝐸𝔖␣p\" \"😲\")

")


;; NOTE: Consider using an Org file as a data source.
(setq my/daily-review-questionnaire
      '(
        ;; TODO: Make Weekly review get trend insights
        ;; ⇒ “Average Stress this week: +0.5”
        ;; ⇒ “Exercise streak: 3/5 days”
        ;; ⇒ Notes on emotional patterns?
        ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
        ;; Mandatory questions asked each day                                       ;;
        ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
        ("Happiness: Am I at peace with where I am right now?"
         ;; Am I happy? To find what's not making me happy and to prioritize what I should do because everything emanates from me and my internal state
         ;; Consider adding note follow-ups via “…” to some of these options. In the future, after I've used this often enough!
         "-1  --  Abysmal Low     --  I hate life."
         " 0  --  Low             --  What am I doing with my life?"
         " 1  --  Medium          --  Things are OK."
         " 2  --  High            --  I love my life ᕦ( ᴼ ڡ ᴼ )ᕤ"
         " 3  --  Extremely High  --  I'm king of the world!")
        ("Stress: How high are the demands upon me? Am I managing everything well?"
         " 2  --  Low             --  Things are chill; I'm gonna spend the day with my kids"
         " 1  --  Medium          --  Things are OK. It's just another day."
         " 0  --  High            --  People are getting on my nerves. ⚠️ Stress ≡ Pot Belly!"
         "-1  --  Extremely High  --  I have so much to do; I'm freaking out!")
        ("Energy: How high is my capacity to do work? To be around others? Around myself?"
         "-1 --  Abysmal Low / Drained / Lacking Motivation  --  I need coffee and sleep."
         "0  --  Low / Sluggish                              --  I need coffee"
         "1  --  Medium / Calm                               --  I'm chill, doing my thing."
         "2  --  High / Enthusiastic                         --  I'm king of the world!")
        ("Energy Window: When was I most focused or energised?"
         "0  --  Morning   --  6am-12pm"
         "0  --  Afternoon --  12pm-3pm")
        ("Hours Slept: How was my sleep last night?"
         "0  --  I slept                                     --  Man, I need to get my life together! ⚠️ Poor Sleep ≡ Pot Belly!"
         "1  --  I slept before midnight and awoke at ~7am   --  Good, but I can do better!"
         "2  --  I slept around 10pm and awoke at ~5am       --  Nice! Living the best life! Getting things done!" )
        ("How I Slept: How did I fall asleep last night?"
         "0  --  On my phone till exhaustion                 --  Man, I need to get my life together!"
         "1  --  My phone was on the other side of the room  --  Good, but I can do better!"
         "2  --  Cuddling my wife                            --  Nice! Living the best life!")
        ("Accomplished: I feel like I got done today what I set out to do?"
         "0  --  Nope…     --  Review my schedule in the morning and ensure it's a doable day!"
         "1  --  Almost…   --  Focus on the important tasks"
         "2  --  Yup…      --  Nice! Living the best life! Getting things done!"
         )
        ("Coffee: How many cups of coffee did I drink?"
         " 0  --   Zero   --  Nice! Exercise gives me energy!"
         "-1  --   One    --  I want to get things done."
         "-2  --   Two    --  I didn't eat well today, nor drink enough water."
         "-3  --   Three  --  Man, I need to get my life together!")
        ;; Exercise questions. TODO: Make Weekly Review remind me to increment exercise duration
        ("Water: Did I drink an entire bottle of water today?"
         "-1  --  Nope! Coffee, sugar, pop!     --  Fatigue! Low Energy! Headaches! Dry Mouth! Mood swings!"
         "1   --  Yup                           --  Optimal brain! Mood stability! Support weight management!")
        ("Running: Did I go for a  ﴾7-minute﴿  run today?"
         "-1  --  Nope    --  Why!? Don't you want to love your body! 💢 Be better, man!"
         "1   --  Yup     --  Nice! Lose the pot belly! 🫖")
        ("Push ups: Did I do  ﴾12﴿  push-ups today?"
         "-1  --  Nope    --  Why!? Don't you want to love your body! 💢 Be better, man!"
         "1   --  Yup     --  Nice! Lose the pot belly! 🫖")
        ("Jump Rope: Did I do  ﴾30﴿  skips today?"
         "-1  --  Nope    --  Why!? Don't you want to love your body! 💢 Be better, man!"
         "1   --  Yup     --  Nice! Lose the pot belly! 🫖")
        ("Bicep Curls: Did I do  ﴾10﴿  curls today?"
         "-1  --  Nope    --  Why!? Don't you want to love your body! 💢 Be better, man!"
         "1   --  Yup     --  Nice! Lose the pot belly! 🫖")
        ;; In due time: HIIT via Youtube; e.g., Crunches, Mountain Climbers, Russian Twists?
        ;; Also: Cycling? Karate Kata? Full Strength Training?
        ;; Did I stay within my calorie range?
        ;; Did I eat balanced meals (protein, fiber, healthy fats)?
        ;; Did I snack out of hunger, boredom, or habit?
        ;; +Did I emotionally eat today? If so, why?+
        ;;
        ;; /Consistency beats perfection!/
        ;; ("Calories: Did I stay within my calorie range?"
        ;;  "-1  --  Overeating / Snacking Mindlessly"
        ;;  " 0  --  Ate more than planned"
        ;;  " 1  --  Stayed within limits!"
        ;;  " 2  --  Tracked & ate healthy meals!")
        ("Nutrition: Did I eat balanced meals (protein, fiber, healthy fats)?"
         "-1  --  No idea / Ate junk -- Meal prep reduces unhealthy food reliance."
         " 0  --  Kinda tried -- ? "
         " 1  --  Well-balanced meals! -- ? ")
        ;; ("Snacking: Did I snack out of hunger, boredom, or habit?"
        ;;  "-1  --  Boredom / Emotion"
        ;;  " 0  --  Minor grazing"
        ;;  " 1  --  No snacking or only fruit/nuts!")
        ;; ("WaistMeasurement: What's my current wasit measure in cm?")
        ;; ("Fullness: Did I stop eating when satisfied?"
        ;;  "-1 -- Ate until overstuffed"
        ;;  " 0  -- Ate a bit much"
        ;;  " 1  -- Ate to satisfaction")

        ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
        ;; Open ended questions (i.e., no options)                                  ;;
        ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
        ("Relaxation: The most relaxing thing I did was …")
        ;; When did I feel drained, frustrated, or stressed?
        ("Motivation: Why was I or wasn't motivated for something today?")
        ("Tomorrow: What’s the one thing I must do tomorrow to feel accomplished?")



        ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
        :random  ;; 2 questions randomly chosen and asked each day                  ;;
        ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
        ;; “Thematic” prompts: Each property acts as a theme.

        ("Time: Am I happy with how I am spending my time?") ;; Did I use most of my time wisely?
        ("Time: Where did most of my time go today?")
        ("Time: Did I control my schedule, or did my schedule control me?")

        ("Closure:  What can I let go of today?")
        ("Closure: What am I carrying into tomorrow?")

        ;; NOTE: These all use the “same” key, so only one of them will randomly be selected.
        ("Service: Was there anything I could easily do for someone else that I didn't do? Why not?")
        ("Service: Have I done anything to help someone in any way? Because a life lived only for oneself is only partly fulfilling.")
        ("Service: Did I wrong anyone who I owe amends to?")

        ("Values: What things are most important to me? (both things achieved and not yet achieved)")
        ("Values: Did it (whatever thing happened during the day) matter? To identify recurring things that either need to be dropped or addressed to better facilitate mental health.")
        ("Values: Did today matter? i.e., if I had slept all day, would anything really be any different?")

        ("Goal Getting: What did I do today to help achieve the things I have not yet achieved?")
        ("Goal Getting: What will I do tomorrow to further my achievement of things most important to me?")
        ("Goal Getting: Was I working on what truly matters, or just staying busy?")

        ;; ⇒ more positive thoughts, unlocked :)
        ("Gratitude: What am I grateful for today?") ;;  Makes you look at the big picture while appreciating something small that may be otherwise taken for granted.
        ("Anxiety: What problem is still on your mind, and what needs to be true for you to feel that this problem is resolved?")
        ("Worry: What am I worried about?") ;; Really helps clarify what to prioritize the next day, and gets the worries out of my head and onto paper right so I don't have to think about them in bed.

        ("Approval: What did I do today that I approve of?") ;; gets you out of all or nothing thinking. Do you approve of getting out of bed? Drinking water?
        ("Approval: What did I do well today? What did I do poorly today? What am I most grateful for? What is my goal?")
        ("Pride: What am I proud of?")

        ("Fall Short: Where did I fall short?")
        ("Distraction: What distracted me or slowed me down?")
        ("Procrastination: Was I procrastinating? Why?")
        ("Change: What is 1 thing I will do differently tomorrow?")
        ("Betterment: What can I do to be better tomorrow than I was today?")
        ("Improvement: How can anything I'm doing be improved upon? So that I can grow as a person and have more effectiveness in things I do.")

        ("Direction: Where am i going? What did i learn? What did i do that i liked? What can i do better?")
        ("Growth: What did I learn today?")
        ("Growth: Who do I need to be in order to master the day I had today. And how can I challenge myself to be that tomorrow.") ;; It helps with perspective, integrity and accountability.

        ("Annoyance: Of the things that happened to me today, what made me go “what the fuck?”")
        ("Joy: Of the things that happened to me today, what made me go “fuck yeah!”")
        ("Stress: Of the things that happened to me today, what made me go “oh fuck!”")

        ("Discomfort: What’s the most uncomfortable thing you encountered today?")
        ("Authenticity: What’s the most uncomfortable truth you said out loud today?")
        ("Inauthenticity: What did you mentally push aside today instead of thinking it through and openly saying your conclusions?")
        ("Rumination: What did you think about most today?")

        ("Competence:  What problems did I solve?")

        ("Self-Care: Did I put myself last today?") ;; Did I do myself justice today? If not, what will I do differently tomorrow?
        ))



(defun my/randomize (list)
  "Shuffle the elements in LIST."
  (--sort (< (random 2) 1) list))


;; DONE: Make this take 2 keyword args:
;; ⇒ :questions
;; ⇒ :action, a function to run on each property-value pair; e.g., (progn (org-set-property property value) (save-buffer))
;;            This is useful since then the Daily Review immediately adds a property whenever I've answered it, not at the very end.
;;            And the (save-buffer) part saves everything in-case a disaster occurs (eg one of my Lisp methods crashes).
;;            ↑ Make this the default, then I can change it when I write a test against this method.
(cl-defun my/read-daily-review-properties (&key (questionnaire my/daily-review-questionnaire)
                                                (prop-val-action #'cons))
  "Returns a list of (PROPERTY . VALUE) pairs that could be `org-set-property' on a headline.

Makes use of `my/daily-review-questionnaire'.

PROP-VAL-ACTION is run on each property-value pair, including the “Daily␣score”.
The list of such results is returned from this method.

At any time, press `C-.' to toggle adding a customised explanatory note to go along with a selection."
  (-let [(mandatory-questions random-questions) (-split-on :random questionnaire)]
    (let* ((max-possible-score 0)
           (daily-score 0)
           (properties
            (cl-loop
             ;; questionnaire may use the same property name for different questions, so avoid
             ;; prompting user for the same property value, since later ones override earlier
             ;; ones when added to an Org Heading. Note that this questions are chosen randomly
             ;; we do not always select the first “property: prompt” pair  in the questionnaire
             ;; when there are multiple such pairs having the same property name.
             with seen-properties = '()
             ;; Consider mandatory questions and 2 optional questions, chosen at random
             for (heading . option-strings) in (-concat
                                                (my/randomize mandatory-questions)
                                                (-take 2 (my/randomize random-questions)))
             for heading-info = (s-split ":" heading)
             ;; Org Properties cannot use Unicode space “ ” in their names, but it seems
             ;; that they can use the visual space “␣” in their name (among other Unicode).
             ;; E.g., "how i slept amigo" ⇒ "how␣i␣slept␣amigo"
             ;; NOTE: Org-ql with “ (regexp "\n.*amigo") ” will find such an entry.
             for property = (s-replace " " "␣" (cl-first heading-info))
             for prompt₀ = (cl-second heading-info)
             for prompt = (if (s-ends-with? " " prompt₀) prompt₀ (concat prompt₀ " "))
             for options = (--map (make-my/option-from-string it) option-strings)
             for is-open-ended? = (null options)
             unless (member property seen-properties)
             collect
             (funcall prop-val-action
                      (progn (push property seen-properties) property)
                      (if is-open-ended?
                          (read-from-minibuffer prompt)
                        (cl-incf max-possible-score (apply #'max (mapcar #'my/option-score options)))
                        ;; If the user presses “C-.” they toggle on “note entry”.
                        (let (note-has-been-requested
                              (my/note-map (make-sparse-keymap)))
                          (define-key my/note-map (kbd "C-.")
                                      (lambda () (interactive)
                                        (setq note-has-been-requested (not note-has-been-requested))
                                        (message (if note-has-been-requested "[You can enter a note after making a selection!]"
                                                   "[No entry note will be requested after selection.]"))))
                          (set-keymap-parent my/note-map minibuffer-local-map) ;; So that ⟨ENTER⟩ finalises the minibuffer, and not a literal new line!
                          (setq my/show_C-._message t)
                          (minibuffer-with-setup-hook
                              (lambda () (use-local-map (copy-keymap my/note-map)))
                            (consult--read (--map (my/option-label it) options)
                                           :prompt prompt
                                           :require-match t
                                           :annotate (lambda (label)
                                                       (format "\t ⟨ %s ⟩" (my/option-description (assoc-by-label options label))))
                                           ;; Initial message shown in minibuffer: This is a message, not default input string.
                                           :state (lambda (action candidate)
                                                    (when my/show_C-._message
                                                      ;; Note: Did not work as expected: (equal action 'setup)
                                                      (message (concat
                                                                (propertize "Press" 'face `(bold (foreground-color . "grey")))
                                                                (propertize " C-. " 'face '(bold (foreground-color . "maroon")))
                                                                (propertize "to toggle entering a note after making a selection" 'face `(bold (foreground-color . "grey")))))))
                                           :lookup (lambda (label _ _ _)
                                                     (-let [option (assoc-by-label options label)]
                                                       (cl-incf daily-score (my/option-score option))
                                                       ;; If label ends in “…” or “C-.” pressed, prompt for a note.
                                                       (when (or (s-ends-with? "…" label) note-has-been-requested)
                                                         (setq my/show_C-._message nil)
                                                         (-let [note (s-trim (read-from-minibuffer "Enter an explanatory note [ENTER to skip] "))]
                                                           (unless (s-blank? note)
                                                             (setf (my/option-description option) note))))
                                                       (pretty-print option)))))))))))
      ;; Prepend a computed “daily score” property. Hopefully this value increases with time.
      (cons
       (funcall prop-val-action "Daily␣score"
                (thread-last daily-score
                             float
                             ;; Note:  (thread-last x (/ max) (/ 100)) = (/ 100 (/ max x)) = (* 100 (/ x max))
                             (/ max-possible-score)
                             (/ 100)
                             (format "%.2f%%")))
       properties))))




(defun my/org-align-property-values ()
  "Align Org property drawer by property name, then a digit, then on “--” markers.

Further reading:
→ https://pragmaticemacs.wordpress.com/2016/01/16/aligning-text/
→ https://blog.lambda.cx/posts/emacs-align-columns/
"
  (interactive)
  (save-excursion
    ;; Restrict to active region or current drawer
    (let* ((beg (if (use-region-p)
                    (region-beginning)
                  (save-excursion
                    (re-search-backward "^:PROPERTIES:" nil t)
                    (point))))
           (end (if (use-region-p)
                    (region-end)
                  (save-excursion
                    (re-search-forward "^:END:" nil t)
                    (point)))))
      ;; Pass 0: Align on property key, ie according to the first space
      (align-regexp beg end " " 0) ;; This works in general, to align Org properties: “M-x align-regexp ⟨RET⟩ ⟨SPACE⟩ ⟨RET⟩”
      ;; Pass 1: Align on the first ‘score value’: The first possibly negative number after a colon and whitespace.
      (execute-kbd-macro (kbd "C-u M-x align-regexp RET :\\(\\s-*\\) [-]?[0-9]+ RET RET RET n"))
      (align-regexp beg end ":\\(\\s-*\\) [-]?[0-9]+")
      ;; Pass 2: Align on all `--`
      (execute-kbd-macro (kbd "C-u M-x align-regexp RET \\(\\s-*\\)-- RET RET RET y"))

      (my/org-sort-properties))))

(defun my/org-sort-properties ()
  "To be used in my ‘review’ captures."
  (beginning-of-buffer)
  (search-forward ":CREATED:")
  (forward-line)
  (-let [start (point)]
    (search-forward ":END:")
    (beginning-of-line)
    (sort-lines nil start (point))))

;; -*- lexical-binding: t; -*-
;; The Monday standup gates on whether a review has been done this
;; ISO week.  We track the last-reviewed week in `savehist' so it
;; survives restarts.

(require 'easy-access)
(easy-access-mode t)

(defvar wr-last-week nil
  "ISO week number of the last completed review, to avoid double-counting.")

(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables 'wr-last-week))

(defun wr-done-this-week-p ()
  "Non-nil if a weekly review was already completed this ISO week."
  (equal wr-last-week (ts-week-of-year (ts-now))))

(defun wr--record-week ()
  "Record that a review was completed for the current ISO week."
  (setq wr-last-week (ts-week-of-year (ts-now))))

(add-to-list 'load-path "~/life-overview/")
(require 'life-overview)
(setq life-overview-birthday my\birthday)

( progn

    (defun wr--heading () ;; From Chaos to Clarity!
      "Return the Org capture template string for this week's review entry.
This is used as the TEMPLATE argument to `def-capture', so it must
return a string — not insert anything.  `org-capture' expands %T
into an active timestamp.

The heading is SCHEDULED for the moment the review begins, with a
2h Effort estimate, so that `wr-validate-week' sees the review
itself as a first-class block on today's calendar.  A Monday
weekly review that quietly eats 2h is the single most common way
Monday ends up overcommitted."
      (format (concat "* Weekly Review & Weekly Resolution ♯%s :%s:Weekly:Review:\n"
                      "SCHEDULED: <%s>\n"
                      ":PROPERTIES:\n"
                      ":CREATED: %%T\n"
                      ":Effort: 2:00\n"
                      ":WHY_PROMISE: A progress report is a promise report. Your word is on the line.\n"
                      ":WHY_REVIEW: Ensure everything is on track! Be proactive, not reactive!"
                      " Be in control of my life! 😌 Have a sense of closure for last week,"
                      " to start this week on a positive note! ☺️\n"
                      ":WHY_TERSE: Be specific, tangible, and observable. Use numbers, names, and dates."
                      " Report only essentials. Reference other documents if necessary"
                      " but leave out definitions, descriptions, and B.S."
                      " A progress report is just the headlines, not a Sunday edition.\n"
                      ":END:\n\n"
                      "%s\n\n"
                      "/Declare your goals. Confront your results. Adjust to living in reality./\n"
                      "/Be specific, tangible, and observable. Use numbers, names, and dates./\n"
                      "/Keep it to one page. Report only essentials — headlines, not a Sunday edition./\n")
              (ts-week-of-year (ts-now))
              (ts-month-name (ts-now))
              (format-time-string "%Y-%m-%d %a %H:%M")
              (life-overview-summary)))



    (defun wr--insert-life-scores ()
      "Prompt for Social, Faith, Marriage, Health scores.
       Inserts the composite daily score into the heading and aligns properties."
      (my/read-daily-review-properties
       :questionnaire '(("SocialScore: Did I see family *and* did I call or message a friend?"
                         " 0  --  No             --  What am I doing with my life?"
                         " 1  --  Yes…           --  Sweet, who was it? What did you do?")
                        ("FaithScore: Did I go to this Mosque this week? Or read passages from the Quran?"
                         " 0  --  No             --  What am I doing with my life?"
                         " 1  --  Yes…           --  Sweet, what did you do?")
                        ("MarriageScore: How are things with my wife?"
                         "-1  --  Abysmal Low     --  I hate life."
                         " 0  --  Low             --  What am I doing with my life?"
                         " 1  --  Medium          --  Things are OK."
                         " 2  --  High            --  I love my life ᕦ( ᴼ ڡ ᴼ )ᕤ"
                         " 3  --  Extremely High  --  I’m king of the world!")
                        ("HealthScore: Did I go for a run or do a workout this week?"
                         " 0  --  No             --  What am I doing with my life?"
                         " 1  --  Yes…           --  Sweet, what did you do?"))
                                        ; 📊 Other metrics to consider keeping track of:
                                        ; ⇒ Hours worked
                                        ; ⇒ Tasks completed
       :prop-val-action (lambda (property value) (org-set-property property value)))
      ;; Add Daily Score to the start of the headline
      (beginning-of-buffer)
      (org-beginning-of-line)
      (insert (format "﴾%s﴿ " (org-entry-get (point) "Daily␣score")))
      (my/org-align-property-values))

) ;; end

( progn

    (defun wr--commit-lint-body ()
      "Return the commit-and-lint checklist as a string.
Splices into the Wrap-up body so the lint-and-commit prompts
ride along with the publish/conclude steps — no separate
\"Closing up last week\" wrapper heading required."
      (let* ((♯lines (save-restriction (widen) (count-lines (point-min) (point-max))))
             (last-time (s-trim (shell-command-to-string "git log -1 --pretty=%s")))
             ;; Note that there's no `git push' since this is local ---Github may expose my notes to AI, no thank-you.
             (save-incantation (format "git add .; git commit -m 'Weekly Review Start, save %s lines on %s'" ♯lines  (ts-format))))
        (lf-string "
+ [ ] Commit & push all the changes before the review

  \t 🤖 Last time ∷ ${last-time}
  \t 🛋️ my-life.org line count ∷ ${♯lines}
  \t   # If it’s significantly less, then look at diff to ensure I didn’t lose anything important.
  \t ⁉️ [[elisp:(shell-command-to-string \"${save-incantation}\")][Click to commit!]]

+ [ ] ⁉️ [[elisp:(progn (widen) (funcall-interactively #'org-lint))][Lint my-life.org]]

  \t Importantly this mitigates [[https://en.wikipedia.org/wiki/Link_rot][link rot]]
  \t and ensures that when I do bulk find-replace actions that I haven’t
  \t royally messed things up.
")))


    (defun wr--insert-clock-visuals ()
      "Insert the clock report and pop open the chord/sankey diagram."
      ;; (save-restriction (widen)  (org-clock-report))
      (insert "For additional context, see browser for interactive diagram of where the time went! ⏰")
      ;; Pop open the chord/sankey diagram for a visual overview.  It shells
      ;; out to build an HTML graph and opens a browser ---seconds of blocking
      ;; mid-capture--- so defer it one idle tick: the capture finishes now,
      ;; the diagram pops after.
      (run-with-idle-timer 0 nil #'my/clock-diagram))

    (cl-defun wr--insert-git-commits (&key indent emit-header)
      "Insert a numbered list of git commits merged this week.
Each line links to magit-show-commit for the full diff.

INDENT (default \"\") is prefixed to every emitted line — used to
align the body under a parent numbered item.  EMIT-HEADER, when
non-nil, prints the `*Commits merged this week:*' header."
      (setq indent (or indent ""))
      (-let [raw (let ((default-directory my\work-dir))
                   (string-trim
                    (shell-command-to-string
                     "git log --author=\"Musa\" --since=\"7 days ago\" --format=\"%h\t%s\" --no-merges")))]
        (when emit-header
          (insert "\n\n" indent "*Commits merged this week:*\n"))
        (insert
         (if (string-empty-p raw)
             (concat indent "/(None yet — keep shipping!)/\n")
           (-let [n 0]
             (concat
              (mapconcat
               (lambda (line)
                 (-let [(hash subject) (s-split-up-to "\t" line 1)]
                   (format "%s%d. %s 📚 [[elisp:(let ((default-directory my\\work-dir)) (magit-show-commit \"%s\"))][Details]]"
                           indent (cl-incf n) subject hash)))
               (s-lines raw) "\n")
              "\n"))))))

) ;; end

( progn

    (defun wr--format-effort-suffix (clocked-mins effort-mins)
      "Return a ` (Xh YYm clocked / Xh YYm est., ±Xh YYm SIGN)' suffix string.
When EFFORT-MINS is zero (no estimate on the ticket heading),
fall back to the bare ` (Xh YYm)' clocked-only form — we omit
the estimate noise rather than pretend zero was the plan.
A delta within ±5 minutes is reported as `on target'; wider
gaps are `over' or `under'."
      (let* ((ch (/ clocked-mins 60))
             (cm (% clocked-mins 60)))
        (if (zerop effort-mins)
            (format " (%dh %02dm)" ch cm)
          (let* ((eh (/ effort-mins 60))
                 (em (% effort-mins 60))
                 (delta (- clocked-mins effort-mins))
                 (adelta (abs delta))
                 (dh (/ adelta 60))
                 (dm (% adelta 60))
                 (sign (cond ((<= adelta 5) "±")
                             ((> delta 0)  "+")
                             (t            "-")))
                 (word (cond ((<= adelta 5) "on target")
                             ((> delta 0)  "over")
                             (t            "under"))))
            (format " (%dh %02dm clocked / %dh %02dm est., %s%dh %02dm %s)"
                    ch cm eh em sign dh dm word)))))

    (cl-defun wr--insert-jira-tickets (&key indent emit-header)
      "Insert a summary of Jira tickets worked on this week.
Shows ticket ID, title, Gerrit status, time spent, and — when the
Jira heading carries an `Effort' property — the estimate and the
clocked-vs-estimated delta.  The delta is the whole point: it
demonstrates where the week's planning assumptions drifted.

INDENT (default \"\") is prefixed to every emitted line — used to
align the body under a parent numbered item.  EMIT-HEADER, when
non-nil, prints the `*Jira tickets worked on this week:*' header;
callers that want to fold the header into a numbered item title
pass nil and emit the header themselves."
      (setq indent (or indent ""))
      (let* ((end-date (format-time-string "%Y-%m-%d"))
             (start-date (format-time-string
                          "%Y-%m-%d"
                          (time-subtract (current-time)
                                         (days-to-time 7))))
             (tickets (wr--jira-tickets-clocked-in-range start-date end-date)))
        (when tickets
          ;; Titles come from `org-agenda-gerrit--get-jira-title' or
          ;; from the clock heading — no additional Jira API calls needed.
          (when emit-header
            (insert "\n\n" indent "*Jira tickets worked on this week:*\n"))
          (let ((total-minutes 0)
                (total-effort-minutes 0)
                (tickets-with-effort 0)
                (n 0))
            (dolist (entry tickets)
              (let* ((ticket (car entry))
                     (title (or (org-agenda-gerrit--get-jira-title ticket)
                                ('heading (cdr entry))))
                     (minutes ('minutes (cdr entry)))
                     (effort-minutes (or ('effort-minutes (cdr entry)) 0))
                     (status (wr--progress-pulse-ticket-status ticket)))
                (cl-incf total-minutes minutes)
                (unless (zerop effort-minutes)
                  (cl-incf total-effort-minutes effort-minutes)
                  (cl-incf tickets-with-effort))
                (insert (format "%s%d. *%s* %s -- %s%s\n"
                                indent (cl-incf n) ticket title status
                                (wr--format-effort-suffix
                                 minutes effort-minutes)))))
            ;; Aggregate: only show the est./delta fold-in when at least
            ;; one ticket carried an estimate; otherwise the line stays
            ;; the same as before.
            (insert "\n")
            (if (zerop tickets-with-effort)
                (insert (format "%sTotal: %dh %02dm across %d tickets\n"
                                indent
                                (/ total-minutes 60) (% total-minutes 60)
                                (length tickets)))
              (let* ((delta (- total-minutes total-effort-minutes))
                     (adelta (abs delta))
                     (sign (cond ((<= adelta 5) "±")
                                 ((> delta 0)  "+")
                                 (t            "-")))
                     (word (cond ((<= adelta 5) "on target")
                                 ((> delta 0)  "over")
                                 (t            "under"))))
                (insert (format (concat "%sTotal: %dh %02dm clocked / %dh %02dm est."
                                        " across %d tickets (%s%dh %02dm %s,"
                                        " %d estimated)\n")
                                indent
                                (/ total-minutes 60) (% total-minutes 60)
                                (/ total-effort-minutes 60) (% total-effort-minutes 60)
                                (length tickets)
                                sign (/ adelta 60) (% adelta 60) word
                                tickets-with-effort))))))))

) ;; end

( progn

    (defvar wr--privacy-separator-re
      "^-\\{4,\\}Everything Below This Line Is Private-+ *$"
      "Regexp matching the in-section textual privacy separator.
Any content at or below a line matching this regexp is dropped
during Slack-publish — the separator is the explicit, glanceable
privacy gate, far more visible than a `:private:' tag on a
sub-heading.")

    (defun wr--insert-privacy-separator ()
      "Insert the canonical privacy-separator line (matches `wr--privacy-separator-re').
Everything a section inserts after this stays out of the Slack
publish --- we prefer this one glanceable in-body gate over a
separate `:private:'-tagged Notes sub-tree."
      (insert "\n----------Everything Below This Line Is Private-------------------------------------------------\n\n"))

    (defface wr-privacy-separator
      '((t :foreground "gray50" :slant italic :inherit org-meta-line))
      "Face for the `--Everything Below This Line Is Private--' separator.
Greyed-out so the line recedes visually — it’s a tripwire, not
narrative content.")

    (defun wr--lock-privacy-separator ()
      "Mark every privacy-separator line in the current buffer as
read-only and apply the dim grey face.  Idempotent — safe to call
multiple times.  The separator is load-bearing: `--promise-section-body'
uses it as the truncation boundary so confidential content below
it never reaches Slack — an accidental edit silently disables the
gate, hence the lock."
      (save-excursion
        (goto-char (point-min))
        (let ((inhibit-read-only t))
          (while (re-search-forward wr--privacy-separator-re nil t)
            (let ((line-beg (line-beginning-position))
                  ;; Include the trailing newline so a backward-delete
                  ;; from the line below cannot merge it into the separator.
                  (line-end (min (point-max) (1+ (line-end-position)))))
              (add-text-properties
               line-beg line-end
               '(face wr-privacy-separator
                 read-only "🔒 The privacy separator is load-bearing — don't edit it."
                 front-sticky nil
                 rear-nonsticky t)))))))

    (defun wr--promise-section-body ()
      "Return the body text of the current Org heading (up to the first child).
Skips the property drawer; strips Org comments; truncates at the
in-section privacy separator (`wr--privacy-separator-re')
so confidential content below it never reaches Slack."
      (save-excursion
        (org-end-of-meta-data t)
        (let* ((body-start (point))
               (body-end (save-excursion
                           (if (org-goto-first-child)
                               (point)
                             (org-end-of-subtree t)
                             (point))))
               (raw (buffer-substring-no-properties body-start body-end))
               ;; Drop the privacy separator line *and everything after it*.
               (public (if (string-match wr--privacy-separator-re raw)
                           (substring raw 0 (match-beginning 0))
                         raw)))
          (->> public
               ;; Axe Org comments (lines starting with #)
               (replace-regexp-in-string "^#.*\n?" "")
               ;; Axe any in-flight placeholder *line* — tokens carry
               ;; the spinner glyph + label, none of which is publishable.
               ;; Better an empty section than a leaked ⟦WR-PLACEHOLDER-§…§⟧.
               (replace-regexp-in-string
                (concat "^.*" wr--placeholder-token-re ".*\n?")
                "")
               (replace-regexp-in-string "\n\\{3,\\}" "\n\n")
               string-trim))))

    (defun wr--promise-cleaned-text ()
      "Extract the Weekly Promise for Slack posting.
Walks the Org tree structurally: for each direct child of the
Weekly Promise heading, gathers the title (bolded) and body text
while skipping :private:-tagged children entirely."
      (save-excursion
        (goto-char (point-min))
        (let (sections)
          (when (org-goto-first-child)
            (while (progn
                     (unless (member "private" (org-get-tags nil t))
                       (let ((title (org-get-heading t t t t))
                             (body  (wr--promise-section-body)))
                         (push (if (string-empty-p body)
                                   (format "*%s*" title)
                                 (format "*%s*\n%s" title body))
                               sections)))
                     (org-get-next-sibling))))
          (string-trim
           (mapconcat #'identity (nreverse sections) "\n\n")))))

    (defun wr--monday-standup-body ()
      "Return the body text under the Monday Standup heading.
This is the content between the property drawer and the first
child heading (i.e., the user-edited standup text, not the
auto-generated sub-sections)."
      (save-excursion
        (goto-char (point-min))
        (unless (re-search-forward "^\\*+ Monday Standup" nil t)
          (user-error "No 'Monday Standup' heading found"))
        (wr--promise-section-body)))

    (defun wr--archive-standup-to-org ()
      "Copy the Monday Standup body into the Standups tree.
Prepends a dated entry under 'Daily Standup Planning', mirroring
what `my/standup' does for daily entries.  If today's entry already
exists, it is replaced with the (potentially updated) content."
      (let ((body (wr--monday-standup-body))
            (today-heading (format-time-string "*** <%Y-%m-%d %a>")))
        (save-excursion
          (find-file org-default-notes-file)
          (widen)
          (goto-char (point-min))
          (unless (re-search-forward
                   "^\\*+ .*Daily Standup Planning" nil t)
            (error "Could not find '** ... Daily Standup Planning' heading"))
          (org-narrow-to-subtree)
          (org-end-of-meta-data t)
          ;; Axe existing entry for today, if present.
          (when (re-search-forward
                 (concat "^" (regexp-quote today-heading)) nil t)
            (org-back-to-heading t)
            (let ((beg (point))
                  (end (save-excursion (org-end-of-subtree t t) (point))))
              (delete-region beg end)))
          ;; Insert at the top (after metadata, before first child).
          (org-end-of-meta-data t)
          (when (re-search-forward "^\\*\\*\\* " nil t)
            (goto-char (match-beginning 0)))
          (insert today-heading "\n\n" body "\n\n")
          (widen)
          (save-buffer))))

    ;; ── Link "since last week" to my previous Slack post ─────────────────────
    ;; Slack permalinks are timestamp-based and can't be computed --- but the
    ;; #standups channel's newest message *by me* IS last week's review (this
    ;; week's isn't posted yet at review time).  We fetch it via the Slack Web
    ;; API using the same User OAuth token the `/slack' skill stores at
    ;; ~/.config/claude-slack/token.  Channel id comes from `my\standups-channel-id'
    ;; (private.el), never hard-coded here.

    (defun wr--browse-social-channel ()
      "Open the #social Slack channel, or explain why it can't.
Guards `my\\social-channel-url' so a missing private setting degrades to
a clear message rather than a silently-swallowed error in the dialog's
process sentinel."
      (if (boundp 'my\social-channel-url)
          (browse-url my\social-channel-url)
        (message "Set `my\\social-channel-url' in private.el to open #social.")))

    (defun wr--insert-social-reminder ()
      "Copy a random fortune/cowsay quote as a Slack code block and prompt to post.
Wraps the result in triple-backticks for Slack, copies it to the
kill-ring, and shows a reminder dialog whose \"Yeah\" button opens
#social.  Review-specific (the weekly review opens with a light #social
post before the heavier reflection), so it lives here rather than in
init.el; `fortune' and `non-blocking-message-box' are general utilities
init.el loads eagerly.

Implementation note: this could be automated via webhooks, but we
deliberately do not --- the goal is genuine human connection."
      (let ((cowsay (fortune)))
        (kill-new (concat "```\n" cowsay "\n```"))
        (when (eq system-type 'darwin)
          (non-blocking-message-box
           :title "⟨1⟩ Post to #social — stay visible!"
           :content "ASCII art copied! Paste it into #social now for a human connection!

:WHY: Remote workers vanish from collective memory. A weekly post keeps you in the conversation.

Share something in *#social* this week — a joke, a link, a photo, a hot take.
Doesn't have to be profound; it just has to be /you/."
           ;; A genuine yes/no: open #social only when you're up for it.
           :buttons '("Yeah, let's do it!" (wr--browse-social-channel)
                      "I'm not in the mood" nil)))))

    (defun wr--slack-token ()
      "Return the Slack User OAuth token, or nil if not set up.
Reads ~/.config/claude-slack/token (written by the slack skill's setup)."
      (let ((f (expand-file-name "~/.config/claude-slack/token")))
        (when (file-readable-p f)
          (string-trim (with-temp-buffer (insert-file-contents f) (buffer-string))))))

    (defun wr--slack-api (method &rest params)
      "Call Slack Web API METHOD with PARAMS alist; return the parsed JSON alist.
Authed via `wr--slack-token'; returns nil on missing token or error."
      (when-let* ((token (wr--slack-token)))
        (let* ((query (mapconcat (lambda (kv)
                                   (format "%s=%s" (car kv) (url-hexify-string (cdr kv))))
                                 params "&"))
               (url (format "https://slack.com/api/%s?%s" method query))
               (raw (with-output-to-string
                      (with-current-buffer standard-output
                        (call-process "curl" nil t nil "-s"
                                      "-H" (format "Authorization: Bearer %s" token)
                                      url))))
               (json (ignore-errors (json-read-from-string raw))))
          (when ('ok json) json))))

    (defvar wr--review-post-markers
      '(":white_check_mark:" ":hammer:" ":construction:" ":calendar:")
      "Slack emoji codes that head the weekly-review sections
\(✅ Completed, 🔨 In Progress, 🚧 Impediments, 📆 Planned).  The
#standups channel gets a *daily* standup from me; only the weekly review
carries these emoji headers, so even one is a near-certain review tell.
We key on the emoji *codes* (e.g. `:hammer:', as they appear in Slack's
raw message text) --- the section word alone (\"Completed\") can show up
in a daily's prose, but `:white_check_mark:' essentially never does.
Match is case-sensitive (`case-fold-search' nil in `wr--review-post-p').")

    (defun wr--review-post-p (text)
      "Non-nil if TEXT looks like a weekly-review post (≥1 emoji section marker).
A review needn't carry all four --- a light week may have no Impediments,
etc. --- so one emoji header suffices; the emojis are specific enough that
one is no false positive.  Holiday-proof, unlike a Monday-date heuristic:
a review posted Tuesday (Monday off) still matches on content."
      (let ((case-fold-search nil))
        (--some (string-match-p (regexp-quote it) text) wr--review-post-markers)))

    (defun wr--latest-slack-permalink ()
      "Return the permalink of my most recent weekly-review #standups post, or nil.
Scans my recent messages for the newest one that looks like a review
\(`wr--review-post-p') rather than a daily standup.  Written before this
week's post exists, that newest review is last week's --- the target of
the \"since last week\" link."
      (when-let* ((chan (and (boundp 'my\standups-channel-id) my\standups-channel-id))
                  (me   (let ((a (wr--slack-api "auth.test"))) (and a ('user_id a))))
                  (hist (wr--slack-api "conversations.history"
                                       `("channel" . ,chan) '("limit" . "100")))
                  (msgs (append ('messages hist) nil))
                  (review (--first (and (equal ('user it) me)
                                        (not ('subtype it))
                                        (wr--review-post-p (or ('text it) "")))
                                   msgs))
                  (ts   ('ts review))
                  (pl   (wr--slack-api "chat.getPermalink"
                                       `("channel" . ,chan) `("message_ts" . ,ts))))
        ('permalink pl)))

    (defun wr--since-last-week-line ()
      "Return the \"progress report\" line, linking \"since last week\" to my
previous Slack post when one is reachable; plain text otherwise."
      (let ((url (ignore-errors (wr--latest-slack-permalink))))
        (if url
            (format "/Below is a progress report [[%s][since last week]] and what I intend to do this week./"
                    url)
          "/Below is a progress report since last week and what I intend to do this week./")))

    (defun wr--publish-promise ()
      "Publish the Weekly Promise: copy to clipboard, open #standups, archive to Org.
Fail-closed: `wr-validate-week' runs first and aborts (via
`user-error') if the coming week is un-schedulable — no clipboard
mutation, no browser navigation, no archive write.  A promise
you cannot deliver on is worse than no promise at all."
      (interactive)
      (unless current-prefix-arg (wr-validate-week))
      (let ((text (wr--promise-cleaned-text)))
        ;; 1. Convert Org → Slack mrkdwn and copy to clipboard.
        (my/copy-as-slack text)
        ;; 2. Open #standups in the browser.
        (browse-url my\standups-channel-url)
        ;; 3. Archive the Monday Standup body into the Standups org tree.
        (wr--archive-standup-to-org)
        (message "Weekly promise copied to clipboard & archived! Paste it into #standups.")))

) ;; end

( progn

    (defvar wr--placeholder-counter 0
      "Monotone counter for placeholder gensym suffixes.")

    (defvar-local wr--placeholders nil
      "Alist of (TOKEN . PLIST) for outstanding placeholders in this buffer.
PLIST keys: :kind, :start-marker, :end-marker, :spinner, :timer,
:retry-thunk.")

    (defface wr-placeholder
      '((t :foreground "DarkOrange3" :slant italic :inherit org-meta-line))
      "Face for in-flight Weekly Review fetch placeholders.
Distinct from `wr-privacy-separator' — placeholders are
*temporary*, not load-bearing, so visible (orange) rather than
recessed (grey).")

    (defvar wr--placeholder-token-re
      "⟦WR-PLACEHOLDER-§[^§]+§⟧"
      "Regexp matching any Weekly-Review placeholder token.
Used by `wr--promise-cleaned-text' to strip stray
tokens from the Slack export when publishing mid-fetch.")

    (cl-defun wr--insert-placeholder
        (kind &key label retry-thunk resolver)
      "Insert a unique read-only placeholder at point and start its spinner.
KIND is a symbol (e.g., `completed', `done-items') naming the
fetch this slot is waiting on.  LABEL is the human-facing
description shown beside the spinner glyph.  RETRY-THUNK is an
optional 0-arg function the failure-path can call to re-fire the
fetch.  RESOLVER is a 1-arg function called with this placeholder's
token from `--try-render-all'; it should either resolve the
placeholder (when its inputs are ready) or no-op.
Returns the token string."
      (require 'spinner)
      (let* ((suffix (format "%s-%d" kind
                             (cl-incf wr--placeholder-counter)))
             (token  (format "⟦WR-PLACEHOLDER-§%s§⟧" suffix))
             (label  (or label (format "fetching %s…" kind)))
             (visible (format "⏳ %s  %s" token label))
             (start  (point-marker))
             (sp     (spinner-create 'progress-bar t 10)))
        (insert (propertize
                 visible
                 'read-only "🔒 In-flight Weekly Review fetch — wait or 🔁 retry."
                 'front-sticky nil
                 'rear-nonsticky t
                 'face 'wr-placeholder
                 'wr-placeholder-token token))
        (insert "\n")
        (let ((end (point-marker))
              (timer (run-at-time
                      60 nil
                      (lambda ()
                        (wr--fail-placeholder
                         token "60s deadline hit")))))
          (set-marker-insertion-type end nil)
          (push (cons token (list :kind kind
                                  :start-marker start
                                  :end-marker end
                                  :spinner sp
                                  :timer timer
                                  :retry-thunk retry-thunk
                                  :resolver resolver))
                wr--placeholders))
        (spinner-start sp)
        token))

    (defun wr--resolve-placeholder (token replacement)
      "Replace the buffer span for TOKEN with REPLACEMENT string.
Idempotent — if TOKEN is no longer in the registry (already
resolved or capture aborted) does nothing.  Stops the spinner,
cancels the deadline timer, and clears read-only properties
before splicing in REPLACEMENT (which Org's fontifier reclaims
on the next idle cycle)."
      (when-let* ((entry (assoc token wr--placeholders))
                  (plist (cdr entry))
                  (start (plist-get plist :start-marker))
                  (end   (plist-get plist :end-marker))
                  (sp    (plist-get plist :spinner))
                  (timer (plist-get plist :timer))
                  (buf   (marker-buffer start)))
        (when (timerp timer) (cancel-timer timer))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (spinner-stop sp)
            (let ((inhibit-read-only t))
              (delete-region start end)
              (save-excursion
                (goto-char start)
                (insert replacement)))))
        (setq wr--placeholders
              (assoc-delete-all token wr--placeholders))
        (set-marker start nil) (set-marker end nil)))

    (defun wr--fail-placeholder (token reason)
      "Replace TOKEN with a ⚠️ error note + a clickable retry link.
The retry link, when clicked, calls the placeholder's
`:retry-thunk' (if any) — which should re-fire the original
fetch and install a fresh placeholder at the same logical site."
      (when-let* ((entry (assoc token wr--placeholders))
                  (plist (cdr entry))
                  (kind  (plist-get plist :kind))
                  (thunk (plist-get plist :retry-thunk)))
        (wr--resolve-placeholder
         token
         (if thunk
             (let ((handle (format "wr-retry-%d"
                                   (cl-incf wr--placeholder-counter))))
               (put 'wr--retry-thunks (intern handle) thunk)
               (format "⚠️ %s fetch failed: %s — [[elisp:(wr--retry %S)][🔁 retry]]"
                       kind reason handle))
           (format "⚠️ %s fetch failed: %s — (no retry registered)"
                   kind reason)))))

    (defun wr--retry (handle)
      "Look up HANDLE in the retry-thunk symbol-property bag and call it.
Used by ⚠️-failure-note retry links emitted by `--fail-placeholder'."
      (when-let* ((thunk (get 'wr--retry-thunks (intern handle))))
        (put 'wr--retry-thunks (intern handle) nil)
        (funcall thunk)))

    (cl-defmacro wr--async-section (kind label &rest body)
      "Insert a placeholder for KIND/LABEL and arrange BODY to run on the
next idle tick, replacing the placeholder with its captured output.
BODY runs inside `with-temp-buffer'; whatever it `insert's becomes
the replacement string.  Wrapped in `condition-case' so throws
become ⚠️ failure notes — see [[feedback-def-capture-swallows-throws]]."
      (declare (indent 2))
      `(let ((token (wr--insert-placeholder ,kind :label ,label)))
         (run-with-idle-timer
          0 nil
          (lambda (tok)
            (condition-case err
                (wr--resolve-placeholder
                 tok
                 (with-temp-buffer ,@body (buffer-string)))
              (error
               (wr--fail-placeholder
                tok (error-message-string err)))))
          token)))

) ;; end

( progn

    (defvar wr--cache nil
      "Plist (:items TAGGED-ITEMS :fetching INT).
:fetching counts outstanding async requests (0 = done).
:items is a flat list of (STATUS . ORG-AGENDA-GERRIT-ITEM) cons cells.
STATUS is one of: please-review wip assigned.")

    (defun wr--cache-items ()
      "Return the flat list of (STATUS . ITEM) cons cells from the cache."
      (plist-get wr--cache :items))

    (defvar wr--capture-buffer nil
      "The capture buffer for the in-flight Weekly Review.
Set by the orchestration body before any fetch fires, so async
callbacks can `with-current-buffer' the right place when looking
up buffer-local placeholder tokens.")

    (defvar wr--ticket-data-cache nil
      "Per-`--try-render-all' memo of `--week-ticket-data'.
Bound dynamically to a cons cell whose car is t once computed; lets
multiple watchers in the same dispatch share one Org-clock traversal.")

    (defun wr--ticket-data ()
      "Return `--week-ticket-data', memoised within `--try-render-all'."
      (if (and wr--ticket-data-cache
               (car wr--ticket-data-cache))
          (cdr wr--ticket-data-cache)
        (let ((td (wr--week-ticket-data)))
          (when wr--ticket-data-cache
            (setcar wr--ticket-data-cache t)
            (setcdr wr--ticket-data-cache td))
          td)))

    (defun wr--inputs-ready ()
      "Return `(t . done-ids)' if cache + done-items are settled, else nil.
DONE-IDS is the list of Jira IDs from `--done-items-cache' (empty
on `failed').  Used by every settle-watcher to short-circuit
uniformly when fetches haven't landed yet."
      (let ((done wr--done-items-cache)
            (pending (or (plist-get wr--cache :fetching) 0)))
        (when (and (not (eq done 'pending)) (zerop pending))
          (cons t (and (listp done)
                       (-map #'org-agenda-gerrit-item-jira done))))))

    (defun wr--try-render-all ()
      "Dispatch every registered placeholder's `:resolver'.
Each resolver decides for itself whether its inputs are ready;
`--resolve-placeholder' makes resolution idempotent so duplicate
dispatches no-op.  A per-call `--ticket-data-cache' lets sibling
resolvers share one Org-clock traversal.  Iteration order is
*insertion* order (oldest first) so resolvers can publish state
that later siblings consume — see
`--maybe-resolve-planned-{todo,wip}'."
      (when (buffer-live-p wr--capture-buffer)
        (with-current-buffer wr--capture-buffer
          (let ((wr--ticket-data-cache (cons nil nil)))
            (dolist (entry (reverse wr--placeholders))
              (when-let* ((resolver (plist-get (cdr entry) :resolver)))
                (funcall resolver (car entry))))))))

    (defun wr--ensure-full-fetch ()
      "Kick off three async fetches for the weekly review.
Results land in `wr--cache’ as (STATUS . ITEM) cons cells:
  please-review — my open changes awaiting others’ review (Impediments)
  wip           — my open changes with attention/wip (In Progress)
  assigned      — Jira tickets assigned to me but not yet started (Planned)
Each callback also calls `--try-render-all' so any section whose
inputs are now satisfied fills its placeholder immediately."
      (message "🌐 Weekly Review: kicking off async fetches (please-review, wip, assigned-Jira)…")
      (setplist 'wr--retry-thunks nil)
      (setq wr--cache (list :items nil :fetching 3))
      ;; Changes awaiting review: not WIP, not in my attention set.
      (org-agenda-gerrit--fetch-async
       "status:open owner:self -is:abandoned -is:wip -attention:self"
       (lambda (items)
         (plist-put wr--cache :items
                    (append (plist-get wr--cache :items)
                            (--map (cons 'please-review it) items)))
         (cl-decf (plist-get wr--cache :fetching))
         (wr--try-render-all)))
      ;; WIP + changes needing my action (attention set, owner:self).
      (org-agenda-gerrit--fetch-async
       (concat "status:open owner:self -is:abandoned "
               "(is:wip OR attention:self)")
       (lambda (items)
         (plist-put wr--cache :items
                    (append (plist-get wr--cache :items)
                            (--map (cons 'wip it) items)))
         (cl-decf (plist-get wr--cache :fetching))
         (wr--try-render-all)))
      ;; Jira: assigned but not in-flight.
      (org-agenda-gerrit--fetch-jira-async
       (org-agenda-gerrit--assigned-jql)
       (lambda (items)
         (plist-put wr--cache :items
                    (append (plist-get wr--cache :items)
                            (--map (cons 'assigned it) items)))
         (cl-decf (plist-get wr--cache :fetching))
         (wr--try-render-all))))

    (defun wr--week-ticket-data ()
      "Snapshot of this week’s clocked and cached work items.
Returns a plist with keys :in-progress-clocked, :todo-clocked,
:extra-wip, and :extra-todo.

Pure: reads clock entries in Org and the *current* state of
`wr--cache’ — no waiting, no network.  Callers that
need a *complete* cache invoke this from inside a settle-watcher
that fires after `--ensure-full-fetch' has decremented :fetching
to zero (see `wr--maybe-resolve-*')."
      (let* ((end-date (format-time-string "%Y-%m-%d"))
             (start-date (format-time-string
                          "%Y-%m-%d"
                          (time-subtract (current-time)
                                         (days-to-time 7))))
             (clocked (wr--jira-tickets-clocked-in-range start-date end-date))
             (clocked-ids (mapcar #'car clocked))
             ;; Partition clocked tickets by status.
             (in-progress-clocked
              (--filter (let ((s (wr--progress-pulse-ticket-status (car it))))
                          (not (or (string= "MERGED" s) (string= "TODO" s))))
                        clocked))
             (todo-clocked
              (--filter (string= "TODO" (wr--progress-pulse-ticket-status (car it)))
                        clocked))
             ;; Work items from the cache that weren’t clocked this week.
             ;; Each entry is (STATUS . ORG-AGENDA-GERRIT-ITEM).
             (all-tagged (wr--cache-items))
             (extra-tagged
              (--filter (let ((item (cdr it)))
                          (and (org-agenda-gerrit-item-jira item)
                               (not (member (org-agenda-gerrit-item-jira item) clocked-ids))))
                        all-tagged))
             ;; wip/please-review = actively in progress; assigned = not yet started.
             (extra-wip
              (--filter (memq (car it) '(wip please-review)) extra-tagged))
             (extra-todo
              (--filter (eq (car it) 'assigned) extra-tagged)))
        (list :in-progress-clocked in-progress-clocked
              :todo-clocked        todo-clocked
              :extra-wip           extra-wip
              :extra-todo          extra-todo)))

) ;; end

( progn

    (defun wr--decentre (text)
      "Strip the leading centering padding from each line of TEXT.
`org-agenda-gerrit--help-echo' centres its output for the minibuffer
(matching olivetti's visual rhythm).  In the weekly review we insert
hints into an Org buffer where that padding is just wasted horizontal
space.  Uses `replace-regexp-in-string' so text properties (faces)
are preserved."
      (replace-regexp-in-string "^ +" "" text))

    (defun wr--insert-action-hint (ticket)
      "Insert an indented, face-preserving action hint for TICKET.
Looks up TICKET in `wr--cache' and, if found, inserts
the `org-agenda-gerrit--help-echo' hint below the current line — the
same context-sensitive advice that appears in the minibuffer,
with its three-layer face hierarchy (bold action, dimmed metadata,
colour-coded nudge) intact.  Centering padding is stripped."
      (when-let* ((tagged (wr--cache-items))
                  (cell (--first (equal ticket (org-agenda-gerrit-item-jira (cdr it))) tagged))
                  (hint (wr--decentre (org-agenda-gerrit--help-echo (cdr cell)))))
        (insert "   -> " hint "\n")))

    (defun wr--item-label (item)
      "Return a short display string for `org-agenda-gerrit-item' ITEM."
      (let ((jira  (org-agenda-gerrit-item-jira item))
            (title (org-agenda-gerrit-item-title item))
            (url   (org-agenda-gerrit-item-tip-url item)))
        (concat (if jira (org-agenda-gerrit--format-jira-link jira) "")
                (when (and jira title) " ")
                (or title "")
                (when url (format " [[%s][↗]]" url)))))

    (defun wr--insert-numbered-items (tagged-items &optional counter)
      "Insert TAGGED-ITEMS as a numbered Org list with action hints.
TAGGED-ITEMS is a list of (STATUS . ORG-AGENDA-GERRIT-ITEM) cons cells.
COUNTER, when non-nil, is a cons cell whose `car' is the current count —
mutated in place so callers can continue numbering across calls."
      (let ((n (if counter (car counter) 0)))
        (dolist (cell tagged-items)
          (let ((item (cdr cell)))
            (insert (format "%d. %s\n" (cl-incf n) (wr--item-label item)))
            (when-let* ((hint (wr--decentre (org-agenda-gerrit--help-echo item))))
              (insert "   -> " hint "\n"))))
        (when counter (setcar counter n))
        n))

    ;; ── my/org-insert-tree: nesting-aware heading insertion ──────────────────
    ;;
    ;; A single primitive for building Org trees programmatically.  Lexical
    ;; nesting of the macro mirrors Org nesting --- no relation keywords
    ;; (:child/:uncle/:aunt) to remember, which were the source of every
    ;; level-drift bug in the weekly review:
    ;;
    ;;   (my/org-insert-tree "A"          ; child of the heading at point
    ;;      :FOO "bar"                     ; → :FOO: property
    ;;      :body "intro text"             ; → text after the drawer
    ;;      (insert "more body\n")         ; arbitrary forms run inside A
    ;;      (my/org-insert-tree "B"))      ; B is a child of A
    ;;   (my/org-insert-tree "C")          ; C is a sibling of A
    ;;
    ;; Mechanism (no relative `org-demote', so no point-drift fragility):
    ;; the macro reads the *parent* level (the heading at point, or 0 when
    ;; point precedes the first heading), then emits a heading at exactly
    ;; PARENT+1 stars appended after the parent's existing content.  BODY
    ;; runs with point inside the new tree --- its own `my/org-insert-tree'
    ;; calls read the new (deeper) level and nest correctly.  Afterward point
    ;; is restored to the parent heading, so the next sibling call reads the
    ;; same parent level and lands beside, not below.

    (defun my/org-insert-tree--emit (parent level title props)
      "Append a LEVEL-deep heading TITLE with PROPS after PARENT's subtree.
PARENT is a marker on the parent heading, or nil for a top-level heading
\(append at buffer end).  PROPS is a plist; `:body' becomes text after the
drawer, every other `:KEY value' becomes a drawer property.  CREATED is
added automatically.  Leaves point inside the new heading's body.  LEVEL
is an absolute star count, so the result never depends on a relative
demote/promote.  Returns a marker on the new heading."
      ;; Append after the parent's *whole* subtree (existing children
      ;; included), so sequential siblings stack in order.  Navigating from
      ;; the PARENT marker --- not wherever point drifted --- is what keeps
      ;; siblings at the right place regardless of intervening nested trees.
      (if (null parent)
          (goto-char (point-max))
        (goto-char parent)
        (org-end-of-subtree t t)
        (unless (bolp) (insert "\n")))
      (insert (make-string level ?*) " " title "\n")
      (forward-line -1) (end-of-line)
      (let ((heading (save-excursion (org-back-to-heading t) (point-marker))))
        (org-set-property "CREATED" (format-time-string "[%Y-%m-%d %a %H:%M]"))
        (map-do (lambda (prop val)
                  (unless (eq prop :body)
                    (org-set-property (substring (symbol-name prop) 1) val)))
                props)
        (re-search-forward ":END:")
        (insert "\n\n")
        (-when-let (body (plist-get props :body)) (insert body) (insert "\n\n"))
        heading))

    (defun wr--goto-review-heading ()
      "Move point onto the capture buffer's single top heading (the review).
Top-level review sections call this first so each inserts as a child of
the review --- `my/org-insert-tree' then nests relative to it."
      (goto-char (point-min))
      (unless (org-at-heading-p) (org-next-visible-heading 1)))

    (cl-defmacro my/org-insert-tree (title &rest props-and-body)
      "Insert child heading TITLE under the heading at point; run BODY inside it.
PROPS-AND-BODY is a plist of `:KEY value' pairs (drawer properties, plus
`:body' for text after the drawer) followed by optional BODY forms.  BODY
runs with point inside the new tree, so nested `my/org-insert-tree' calls
become children; point is then restored to the parent heading, so
sequential calls read the same parent level and become siblings.  See the
commentary above."
      (declare (indent 1))
      ;; Split leading :KEY value pairs from the trailing body forms.
      (let (props)
        (while (keywordp (car props-and-body))
          (push (pop props-and-body) props)
          (push (pop props-and-body) props))
        (setq props (nreverse props))
        `(let* ((--parent-level (if (org-before-first-heading-p) 0 (org-current-level)))
                (--parent (unless (zerop --parent-level)
                            (save-excursion (org-back-to-heading t) (point-marker)))))
           (my/org-insert-tree--emit --parent (1+ --parent-level) ,title (list ,@props))
           ;; BODY runs inside the new tree; its nested trees read the deeper
           ;; level and recurse.  Afterward restore point to the parent
           ;; heading so the next sibling call reads the same parent level and
           ;; lands beside this tree, not below it.  (`--emit' re-anchors from
           ;; the parent marker, so siblings stack after this whole subtree.)
           (prog1 (progn ,@props-and-body)
             (when --parent (goto-char --parent) (set-marker --parent nil))))))

) ;; end

( progn

    (defun wr--extract-jira-ids (beg end)
      "Extract all Jira ticket IDs (e.g., PROJ-123) between BEG and END.
Returns a deduplicated list of uppercase strings."
      (let (ids)
        (save-excursion
          (goto-char beg)
          (while (re-search-forward
                  (concat "\\b\\(" (regexp-opt my\jira-project-prefixes)
                          "-[0-9]+\\)") end t)
            (push (upcase (match-string 1)) ids)))
        (delete-dups (nreverse ids))))

    (defun wr--previous-section-jiras (heading-re)
      "Return Jira IDs from HEADING-RE in the previous weekly review.
HEADING-RE is a regexp matching the section heading (e.g.,
\"^\\\\*+ 📆 Planned\").  The previous review is identified as the
second-most-recent match (newest-first); the first is the review
currently being written.  Returns nil if no previous review exists."
      (save-excursion
        (goto-char (point-min))
        (when (search-forward "🌿 Reviews 🌱" nil t)
          (let ((parent-end (save-excursion (org-end-of-subtree t t)))
                (positions nil))
            (save-excursion
              (while (re-search-forward heading-re parent-end t)
                (push (point) positions)))
            (when (>= (length positions) 2)
              (let* ((pos (1 positions))
                     (end (save-excursion
                            (goto-char pos)
                            (org-end-of-subtree t t))))
                (wr--extract-jira-ids pos end)))))))

    (cl-defun wr--insert-accountability
        (&key prev-heading current-headings motto success-msg fail-verb)
      "Generic accountability check between weekly review sections.
PREV-HEADING is the regexp for last week's source section.
CURRENT-HEADINGS is a list of regexps for this week's target sections
\(items appearing in ANY of them count as progressed).
MOTTO is the Org comment inserted before the result.
SUCCESS-MSG is the 😄 message when nothing is missed.
FAIL-VERB is the action word for the 😦 message (e.g., \"get these
done\" or \"start these\")."
      (let ((promised (wr--previous-section-jiras prev-heading)))
        (when promised
          (let* ((current-ids
                  (-mapcat
                   (lambda (re)
                     (save-excursion
                       (when (re-search-backward re nil t)
                         (let ((beg (point))
                               (end (save-excursion
                                      (org-end-of-subtree t t))))
                           (wr--extract-jira-ids beg end)))))
                   current-headings))
                 (missed (-difference promised current-ids)))
            (insert (format " # Try to move items upward: %s\n" motto))
            (if (null missed)
                (insert (propertize success-msg
                                    'face '(bold (:foreground "sea green")))
                        "\n")
              (insert (propertize
                       (format "😦 You promised to %s, but failed to do so: %s"
                               fail-verb (string-join missed ", "))
                       'face '(bold (:foreground "orange red")))
                      "\nWhy? What happened!? Did you underestimate the effort"
                      " required or did you get sidetracked helping someone else?"
                      " That's useful info to surface in the report!\n"))))))

    (defun wr--insert-completed-accountability ()
      "Accountability: did we finish last week's In Progress items?"
      ;; Titles may be wrapped in an org-link (e.g. ✅ Completed links to its
      ;; Jira JQL view), so each pattern tolerates an optional `[[…][' prefix
      ;; between the stars and the emoji --- matching both this week's linked
      ;; headings and prior weeks' plain ones.
      (wr--insert-accountability
       :prev-heading    "^\\*+ \\(?:\\[\\[[^]]*\\]\\[\\)?🔨 In Progress"
       :current-headings '("^\\*+ \\(?:\\[\\[[^]]*\\]\\[\\)?✅ Completed")
       :motto           "from \"In Progress\" to \"Completed.\""
       :success-msg     "😄 Everything that was In Progress last week, you actually shipped!"
       :fail-verb       "get these done"))

    (defun wr--insert-in-progress-accountability ()
      "Accountability: did we start last week's Planned items?"
      (wr--insert-accountability
       :prev-heading    "^\\*+ \\(?:\\[\\[[^]]*\\]\\[\\)?📆 Planned"
       :current-headings '("^\\*+ \\(?:\\[\\[[^]]*\\]\\[\\)?🔨 In Progress"
                           "^\\*+ \\(?:\\[\\[[^]]*\\]\\[\\)?✅ Completed")
       :motto           "from \"Planned\" to \"In Progress.\""
       :success-msg     "😄 Everything you planned last week, you actually started!"
       :fail-verb       "start these"))

    (defun wr--status-display (sym)
      "Return a human-readable string for a work-item cache status SYM.
Mirrors the pcase in `wr--progress-pulse-ticket-status' but takes a
raw status symbol instead of a ticket ID — reused for the ⚠️
conflict prefix in `insert-completed' (where we already have the
sibling work-item's status in hand and need not re-query the cache)."
      (pcase sym
        ('please-review     "IN REVIEW")
        ('wip               "IN PROGRESS")
        ('my-needing-action "NEEDS ACTION")
        ('reviews-needed    "REVIEWS NEEDED")
        ('todo              "TODO")
        ('assigned          "ASSIGNED")
        ('jira-active       "JIRA ACTIVE")
        (_                  (upcase (symbol-name sym)))))

    (defun wr--done-items ()
      "Return `org-agenda-gerrit-item' structs for tickets Done this week.
Fires a synchronous Jira curl call — kept for any caller that
wants blocking semantics; the Weekly Promise orchestration uses
`wr--fetch-done-items-async' instead so it can render
placeholders first and backfill once the network settles."
      (message "🔎 Weekly Review: querying Jira for tickets Done this week (sync)…")
      (let* ((started (float-time))
             (items (-map #'org-agenda-gerrit--item-from-jira-issue
                          (org-agenda-gerrit--query-jira (org-agenda-gerrit--done-jql)))))
        (message "✅ Weekly Review: %d Done item(s) returned (%.1fs)."
                 (length items) (- (float-time) started))
        items))

    (defvar wr--done-items-cache 'pending
      "Cached `org-agenda-gerrit-item' list for tickets Done this week.
Symbol `pending' means the async fetch is in flight (or has not yet
been kicked off); a list (possibly empty) means the fetch returned
successfully; symbol `failed' means the fetch errored out.

Settle-watchers (`wr--maybe-resolve-completed' and the
Impediments/Planned counterparts) check this alongside
`wr--cache' to decide when their section is ready
to render.")

    (defun wr--fetch-done-items-async (callback)
      "Fire the Done-this-week Jira query asynchronously.
Invokes CALLBACK with the list of `org-agenda-gerrit-item' structs
once the curl returns.  `org-agenda-gerrit--fetch-jira-async'
already converts raw Jira issues into items, so we forward
through unchanged."
      (message "🌐 Weekly Review: kicking off async fetch (Done this week)…")
      (org-agenda-gerrit--fetch-jira-async
       (org-agenda-gerrit--done-jql)
       callback))

) ;; end

( progn

    (defun wr--render-done-list (done-items)
      "Return the public Done-this-week numbered list as a string.
Pure: takes DONE-ITEMS (a list of `org-agenda-gerrit-item' structs)
and the current `wr--cache' for ⚠️ conflict-flag
cross-referencing, returns the rendered text.  Used by the
Completed-section settle-watcher to fill its placeholder once
both fetches have settled."
      (with-temp-buffer
        (let* ((cached (wr--cache-items))
               (by-jira (--group-by (org-agenda-gerrit-item-jira (cdr it)) cached))
               (n 0))
          (if (null done-items)
              (insert "- /(nothing resolved this week?! Really?! 🫣 Edit as needed)/\n")
            (dolist (item done-items)
              (let* ((ticket (org-agenda-gerrit-item-jira item))
                     (title  (org-agenda-gerrit-item-title item))
                     (conflict-statuses
                      (->> (cdr (assoc ticket by-jira))
                           (--map (wr--status-display (car it)))
                           (-distinct))))
                (insert (format "%d. %s %s\n"
                                (cl-incf n)
                                (org-agenda-gerrit--format-jira-link ticket)
                                (if conflict-statuses
                                    (format "⚠️ {Jira Done but Gerrit still %s} — %s"
                                            (string-join conflict-statuses ", ")
                                            (or title ""))
                                  (or title "")))))))
          (buffer-string))))

    (defun wr--maybe-resolve-completed (token)
      "If both Done-this-week and the full cache are ready, fill TOKEN."
      (when (wr--inputs-ready)
        (let ((done wr--done-items-cache))
          (wr--resolve-placeholder
           token
           (if (eq done 'failed)
               "⚠️ Done-this-week fetch failed — edit by hand or re-run C-c r w.\n"
             (wr--render-done-list done))))))

    (defun wr--done-jql-absolute ()
      "Return the Done-this-week JQL with ABSOLUTE dates pinning the past 7 days.
`org-agenda-gerrit--done-jql' uses `resolved >= -7d', which is relative
to *now* --- fine for the live fetch, but it would silently re-scope a
months-old archived link to whatever \"this week\" means on the day you
click it.  We pin it to a fixed [7-days-ago, today] window so the
proof-of-work link stays true to the review it lives in.  Jira wants
`yyyy/MM/dd' date literals."
      (let ((today (format-time-string "%Y/%m/%d"))
            (ago   (format-time-string "%Y/%m/%d"
                                       (time-subtract (current-time) (days-to-time 7)))))
        (format (concat "assignee = %s AND statusCategory = Done"
                        " AND resolved >= \"%s\" AND resolved <= \"%s\""
                        " ORDER BY updated DESC")
                org-agenda-gerrit-user ago today)))

    (defun wr--done-jql-url ()
      "Return the Jira issue-navigator URL for this week's resolved tickets.
Uses `wr--done-jql-absolute' (date-pinned) so clicking the ✅ Completed
heading later still opens *this* week's query --- a stable one-click
proof-of-work, even though no single link captures every detail.
Derives the host from `org-agenda-gerrit-jira-base-url' (dropping its
trailing /browse)."
      (format "%s/issues/?jql=%s"
              (replace-regexp-in-string "/browse\\'" "" org-agenda-gerrit-jira-base-url)
              (url-hexify-string (wr--done-jql-absolute))))

    (defun wr--insert-completed ()
      "Insert the ✅ Completed section heading + a placeholder for the Done list.
The public numbered list of shipped Jiras renders into the
placeholder once both the Done-this-week Jira query and the
combined Gerrit cache have settled (the resolver is registered with
the placeholder itself).  Below a textual
`--Everything Below This Line Is Private--' separator we have the
detailed accounting (Sprint Doc, Jira-with-effort, commits,
clock-visuals, archive) — these run synchronously since they read
local state only (or their own `--async-section' placeholder)."
      (wr--goto-review-heading)
      (my/org-insert-tree (format "[[%s][✅ Completed]]" (wr--done-jql-url))
          :DESCRIPTION "what shipped this week"
        (wr--insert-placeholder
         'completed
         :label "fetching Done-this-week Jiras + Gerrit cache…"
         :resolver #'wr--maybe-resolve-completed)

        (wr--insert-privacy-separator)
        (wr--insert-completed-accountability)
        (insert (format "\n1. [[%s][🤔 Update Sprint Doc]]\n" my\sprint-doc-url))
        (insert "\n2. *Jira tickets worked on this week:*\n\n")
        (wr--async-section 'jira-tickets
            "iterating Org clock data for Jira tickets…"
          (wr--insert-jira-tickets :indent "   "))
        (insert "\n3. *Commits merged this week:*\n\n")
        (wr--async-section 'git-commits
            "shelling out to `git log' for the past week…"
          (wr--insert-git-commits :indent "   "))
        (insert "\n4. *Clock visuals:* ")
        (wr--insert-clock-visuals)
        (insert "\n\n5. *Archive completed and cancelled tasks*\n\n")
        (insert "   /Archiving is an act of closure. It says: this is finished./ /A clean task list is a calm mind./\n")
        (insert "   - Look through the ~:LOG:~ for useful information to file away into my References.\n")
        (insert "   - If there’s useful info, capture it with ~C-c C-c~, then archive the original tree for clocking purposes.\n")
        (insert "   - If clocking purposes do not matter, just delete the tree.\n\n")
        (insert "   [[elisp:(org-ql-search org-agenda-files '(and (done) (not (tags \"Top\")) (closed :to (- (calendar-day-of-week (calendar-current-date))))))][📜 Items to review: Mine for useful info then archive or delete. ☑️]]\n")))

    (defun wr--render-in-progress-list (ticket-data blocked-ids)
      "Return the In-Progress numbered ticket list as a string.
Pure: partitions TICKET-DATA's :in-progress-clocked + :extra-wip
slices, suppressing any ticket whose ID is in BLOCKED-IDS (those
belong in 🚧 Impediments or ✅ Completed)."
      (with-temp-buffer
        (let ((n 0))
          (dolist (entry (:in-progress-clocked ticket-data))
            (let* ((ticket (car entry))
                   (title (or (org-agenda-gerrit--get-jira-title ticket)
                              ('heading (cdr entry))))
                   (status (wr--progress-pulse-ticket-status ticket)))
              (unless (member ticket blocked-ids)
                (insert (format "%d. %s %s — %s\n"
                                (cl-incf n)
                                (if ticket
                                    (org-agenda-gerrit--format-jira-link ticket)
                                  "")
                                (or title "") status))
                (when ticket
                  (wr--insert-action-hint ticket)))))
          (let ((counter (cons n nil))
                (extra (--filter (not (member (org-agenda-gerrit-item-jira (cdr it)) blocked-ids))
                                 (:extra-wip ticket-data))))
            (wr--insert-numbered-items extra counter)
            (setq n (car counter)))
          (when (= n 0)
            (insert "- /(None?! Really?! — Edit as needed) 🫣/\n")))
        (buffer-string)))

    (defun wr--maybe-resolve-in-progress (token)
      "If the cache + done-items are both ready, fill TOKEN with the WIP list."
      (when-let* ((ready (wr--inputs-ready)))
        (let* ((done-ids (cdr ready))
               (td (wr--ticket-data))
               (blocked-ids
                (append done-ids
                        (-map (lambda (cell) (org-agenda-gerrit-item-jira (cdr cell)))
                              (--filter (eq (car it) 'please-review)
                                        (wr--cache-items))))))
          (wr--resolve-placeholder
           token
           (wr--render-in-progress-list td blocked-ids)))))

    (defun wr--in-progress-url ()
      "Return the Gerrit search URL for my in-progress changes.
Mirrors the `(is:wip OR attention:self)' slice that fills the 🔨 In
Progress list, so clicking the heading opens the live Gerrit query
behind it --- a one-click proof-of-work.  Unlike ✅ Completed (a Jira
JQL with a fixed week), WIP is inherently \"right now\", so the query
stays relative.  Gerrit's web search lives at `<base>/q/<query>' with
`+' for spaces."
      (format "%s/q/%s"
              org-agenda-gerrit-base-url
              (url-hexify-string
               "status:open owner:self -is:abandoned (is:wip OR attention:self)")))

    (defun wr--insert-in-progress ()
      "Insert the In Progress section heading, placeholder, and trailing scaffolding.
The numbered ticket list lives in the placeholder (filled once
the cache + Done query settle).  The Notes child heading and the
accountability/Sprint-doc paragraph render synchronously since
they don't depend on the network."
      (wr--goto-review-heading)
      (my/org-insert-tree (format "[[%s][🔨 In Progress]]" (wr--in-progress-url))
          :DESCRIPTION "actively working on"
        (wr--insert-placeholder
         'in-progress
         :label "partitioning clock data + Gerrit WIP cache…"
         :resolver #'wr--maybe-resolve-in-progress)
        (insert "# - /(...design docs, discussion threads, or other non-Jira work?)/\n")
        (wr--insert-privacy-separator)
        (insert "1. ➕ Wins: What went well and why? ✅
2. What could have caused things to go so well? Maybe I can duplicate this next week!
3. Re-read [[https://jvns.ca/blog/brag-documents/][Get your work recognized: write a brag document]]\n")
        (wr--insert-in-progress-accountability)
        (insert (format "\n\n[[%s][🤔 Update Sprint Doc]]\n\n" my\sprint-doc-url))))

    (defun wr--insert-reviewer-overload (items)
      "Insert a reviewer-overload hint after the impediment ITEMS.
Aggregates how many impediment items each reviewer appears on, then
inserts a sentence like:

  These impediments may be due to reviewer overload: Ali has 5,
  Hassan has 3, and Hussain has 1 Gerrit items vying for their
  attention, respectively.

Each count is an Org link to the reviewer's full Gerrit attention
dashboard — showing how overloaded they are across ALL of Gerrit,
not just your changes.  This is the real bottleneck signal: a
reviewer with 100 items in their attention set is not ignoring you,
they are drowning."
      ;; Collect unique reviewers from the impediment items.
      ;; ITEMS is a list of (STATUS . ORG-AGENDA-GERRIT-ITEM) cons cells.
      (let ((user-names (make-hash-table :test 'equal)))
        (dolist (cell items)
          (dolist (pair (org-agenda-gerrit-item-reviewer-users (cdr cell)))
            (when (cdr pair)
              (puthash (cdr pair) (car pair) user-names))))
        (when (> (hash-table-count user-names) 0)
          ;; Query Gerrit for each reviewer's FULL attention set size.
          ;; This is the real overload signal — not just your changes.
          (let ((entries nil))
            (maphash
             (lambda (uname full-name)
               (let* ((query (format "attention:%s status:open -is:abandoned"
                                     uname))
                      (results (org-agenda-gerrit--query-sync query '("--dependencies")))
                      (count (length results)))
                 (push (list full-name uname count) entries)))
             user-names)
            (setq entries (--sort (> (2 it) (2 other)) entries))
            (let ((parts
                   (-map
                    (lambda (e)
                      (let* ((name  (car (s-split " " (0 e))))
                             (uname (1 e))
                             (count (2 e))
                             (url (format
                                   "%s/q/attention:%s+status:open+-is:abandoned"
                                   org-agenda-gerrit-base-url uname)))
                        (format "%s has [[%s][%d]]" name url count)))
                    entries)))
              (insert (format
                       "\nThese impediments may be due to reviewer overload: %s Gerrit %s vying for their attention, respectively.\n"
                       (org-agenda-gerrit--format-reviewer-names parts)
                       (if (= (length entries) 1) "item" "items"))))))))


    
    (defun wr--render-impediments-list (done-ids)
      "Return the Impediments please-review list (string).
Pure modulo the synchronous reviewer-overload query — that nested
Gerrit call still runs in the rendering thread; if it grows
problematic we can placeholder-ise it separately."
      (with-temp-buffer
        (let* ((tagged (wr--cache-items))
               (please-review
                (--sort (< (or (org-agenda-gerrit-item-age (cdr it)) most-positive-fixnum)
                           (or (org-agenda-gerrit-item-age (cdr other)) most-positive-fixnum))
                        (--filter (and (eq (car it) 'please-review)
                                       (not (member (org-agenda-gerrit-item-jira (cdr it)) done-ids)))
                                  tagged))))
          (if (null please-review)
              (insert "# - /(none — no outstanding reviews!)/\n")
            (wr--insert-numbered-items please-review)
            (wr--insert-reviewer-overload please-review)))
        (buffer-string)))

    (defun wr--maybe-resolve-impediments (token)
      "If the cache + done-items are both ready, fill TOKEN with the impediments list."
      (when-let* ((ready (wr--inputs-ready)))
        (wr--resolve-placeholder
         token
         (wr--render-impediments-list (cdr ready)))))

    (defun wr--impediments-url ()
      "Return the Gerrit search URL for my changes awaiting others' review.
Mirrors the `please-review' slice (open, mine, not WIP, not in my own
attention set --- i.e. the ball is in a reviewer's court) that fills the
🚧 Impediments list, so clicking the heading opens the live queue behind
it.  Like 🔨 In Progress and unlike ✅ Completed, this is a current-state
Gerrit query (`is:wip'/`attention' have no historical form), so it stays
live rather than date-pinned."
      (format "%s/q/%s"
              org-agenda-gerrit-base-url
              (url-hexify-string
               "status:open owner:self -is:abandoned -is:wip -attention:self")))

    (defvar wr--ooo-title-re
      "\\`\\(?:Busy\\|Home\\|Office\\|OOO\\|OOO.*\\|.* OOO.*\\)\\'"
      "Title regexp for calendar entries that mean I'm away/unavailable.
Shared with the standup gcal cross-check; reused here to surface PTO in
the weekly Impediments so reviewers know which days to expect no
movement.")

    (defun wr--holiday-event-p (ev)
      "Non-nil if gcal event plist EV looks like a public holiday.
Heuristic: it came from a Google \"Holidays in …\" calendar (the
`:title' often carries a 🇨🇦/🇺🇸 flag once subscribed) or its title
ends in \"Day\" / says \"holiday\".  Tuned for the regional-holiday
calendars; refine if real holidays slip through."
      (let ((title (or (plist-get ev :title) "")))
        (or (string-match-p "🇨🇦\\|🇺🇸\\|[Hh]oliday" title)
            (string-match-p "\\(?:Day\\|Eve\\)\\'" title))))

    (defun wr--week-availability-line ()
      "Return a one-line Impediments note of this week's holidays + my PTO, or nil.
Reads the review week from Google Calendar via the standup helper
\(`my/standup-from-schedule--gcal-events-range', which stays in init.el).
Degrades to nil --- never errors mid-review --- when gcalcli or
`my\\gcalcli-calendar' isn't set up, so the section just omits the line."
      (when (and (fboundp 'my/standup-from-schedule--gcal-events-range)
                 (boundp 'my\gcalcli-calendar)
                 (executable-find "gcalcli"))
        (let* ((start (format-time-string "%Y-%m-%d"))
               (end   (format-time-string
                       "%Y-%m-%d" (time-add (current-time) (days-to-time 7))))
               (events (ignore-errors
                         (my/standup-from-schedule--gcal-events-range start end)))
               (ooo-p (lambda (ev) (let ((case-fold-search nil))
                                     (string-match-p wr--ooo-title-re
                                                     (or (plist-get ev :title) "")))))
               ;; Classify each event ONCE: PTO/OOO wins over the holiday
               ;; heuristic, else "OOO Thursday" double-counts (it ends in
               ;; "Day", tripping `wr--holiday-event-p').
               (pto-events (--filter (funcall ooo-p it) events))
               (holiday-events (--filter (and (not (funcall ooo-p it))
                                              (wr--holiday-event-p it))
                                         events))
               (holidays (-distinct (--map (plist-get it :title) holiday-events)))
               (pto (-distinct (--map (format "%s (%s)" (plist-get it :title)
                                              (plist-get it :date))
                                      pto-events))))
          (when (or holidays pto)
            (concat
             (when holidays
               (format "🗓️ *Holidays this week:* %s. " (string-join holidays ", ")))
             (when pto
               (format "🌴 *I'm OOO/PTO:* %s." (string-join pto ", "))))))))

    (defun wr--insert-impediments ()
      "Insert the 🚧 Impediments section heading, placeholder, and Notes child.
The please-review numbered list lives in the placeholder; everything
else is local-state and renders synchronously.  A holidays/PTO note (when
gcal is reachable) rides above the privacy separator so it reaches the
Slack post --- teammates see which days to expect no movement."
      (wr--goto-review-heading)
      (my/org-insert-tree (format "[[%s][🚧 Impediments]]" (wr--impediments-url))
          :DESCRIPTION "who must do what by when?"
        (wr--insert-placeholder
         'impediments
         :label "sorting Gerrit please-review queue by age…"
         :resolver #'wr--maybe-resolve-impediments)
        (insert "# - /(...design docs, discussion threads, or other non-Jira work?)/\n")
        (-when-let (avail (ignore-errors (wr--week-availability-line)))
          (insert "\n" avail "\n"))

        (wr--insert-privacy-separator)
        (insert (concat "0. Are you sure of these impediments are valid? E.g., maybe they're outdated sidequests?

1. ➖ Challenges: What didn’t go well? ⚠️
2. How can I improve to mitigate bad weeks?"
                        (format "[[%s][Open Sprint Doc 🤔 ]] — ensure each item above is listed and assigned!\n\n"
                                my\sprint-doc-url)))))

    (defvar-local wr--impediments-token nil
      "Buffer-local placeholder token for the 🚧 Impediments please-review list.")


    (defun wr--render-planned-todo (ticket-data done-ids)
      "Return `(STRING . FINAL-N)' for the Planned TODO list.
FINAL-N lets the WIP-resume sub-list pick up numbering without
re-walking the partition — see `--maybe-resolve-planned-wip'."
      (with-temp-buffer
        (let ((pn 0))
          (dolist (entry (:todo-clocked ticket-data))
            (let* ((ticket (car entry))
                   (title (or (org-agenda-gerrit--get-jira-title ticket)
                              ('heading (cdr entry)))))
              (unless (member ticket done-ids)
                (insert (format "%d. %s %s\n"
                                (cl-incf pn)
                                (if ticket
                                    (org-agenda-gerrit--format-jira-link ticket)
                                  "")
                                (or title "")))
                (when ticket
                  (wr--insert-action-hint ticket)))))
          (let ((counter (cons pn nil))
                (extra (--filter (not (member (org-agenda-gerrit-item-jira (cdr it)) done-ids))
                                 (:extra-todo ticket-data))))
            (wr--insert-numbered-items extra counter)
            (cons (buffer-string) (car counter))))))

    (defun wr--render-planned-wip-resume (done-ids start-n)
      "Return the WIP-resume sub-list as a string, numbering from START-N+1."
      (with-temp-buffer
        (let ((counter (cons start-n nil)))
          (wr--insert-numbered-items
           (--filter (and (eq (car it) 'wip)
                          (not (member (org-agenda-gerrit-item-jira (cdr it)) done-ids)))
                     (wr--cache-items))
           counter)
          (when (= (car counter) start-n)
            (insert "- /(edit as needed)/\n")))
        (buffer-string)))

    (defvar-local wr--planned-todo-count nil
      "Final numbering of the Planned TODO list, set by its resolver.
The WIP-resume resolver reads this to continue numbering without
re-walking the partition.  nil means TODO hasn't resolved yet.")

    (defun wr--maybe-resolve-planned-todo (token)
      "Resolve the Planned TODO placeholder; stash final count for WIP-resume."
      (when-let* ((ready (wr--inputs-ready)))
        (let* ((rendered (wr--render-planned-todo
                          (wr--ticket-data) (cdr ready))))
          (setq wr--planned-todo-count (cdr rendered))
          (wr--resolve-placeholder token (car rendered)))))

    (defun wr--maybe-resolve-planned-wip (token)
      "Resolve the Planned WIP-resume placeholder once TODO has set its count."
      (when (and (wr--inputs-ready)
                 wr--planned-todo-count)
        (let ((done-ids (cdr (wr--inputs-ready))))
          (wr--resolve-placeholder
           token
           (wr--render-planned-wip-resume
            done-ids wr--planned-todo-count)))))

    (defun wr--insert-planned ()
      "Insert the 📆 Planned section heading + two placeholders + scaffolding.
Two placeholders: one for the TODO numbered list (top), one for
the WIP-resume sub-list (after the manager / reported-by-me links).
Notes child heading and the forward-planning checklist render
synchronously."
      (wr--goto-review-heading)
      (my/org-insert-tree "📆 Planned" :DESCRIPTION "Aim for ~3 Jiras, since rework requires time!"
        (insert "\n # *Tasks marked Urgent from Jira.*\n")
        (setq wr--planned-todo-count nil)
        (wr--insert-placeholder
         'planned-todo
         :label "partitioning clock data + Jira assigned cache…"
         :resolver #'wr--maybe-resolve-planned-todo)

        (wr--insert-privacy-separator)
        (insert "1. 🔀 What will I focus on this week?
2. What $10k tasks do I want done? Why or why not?
3. 😟 Anything I'm worried about, concerned about, or uneasy with? Surface it now --- this is the time.

")
        (insert "\n*What's my manager interested in for this sprint?* ")
        (insert (format "[[%s][Open Sprint Doc 🤔 ]]" my\sprint-doc-url))

        (insert (format "\n*Tickets I reported (personal interest):* [[%s][Open in Jira 🎯]]\n"
                        my\jira-reported-by-me-url))

        (insert "\n*WIP agenda items — open Gerrit changes I should resume.*\n")
        (wr--insert-placeholder
         'planned-wip-resume
         :label "filtering Gerrit WIP slice for resume-this-week list…"
         :resolver #'wr--maybe-resolve-planned-wip)
        (insert "- \n"))

      ;; The forward-planning *process* checklist is a sibling of 📆 Planned
      ;; (both children of the review): content (tickets above) + process
      ;; (checklist here) live in one mental space for "next week".  Being a
      ;; top-level `my/org-insert-tree' call --- not nested in Planned --- it
      ;; lands beside Planned, not inside it.
      (wr--goto-review-heading)
      (my/org-insert-tree "Prioritize and schedule!    [0%]"
        :body "0. [ ] For the Waiting list, have others completed their tasks?

- Agenda view: The list of to-do or waiting tasks without SCHEDULED or DEADLINE


1. [ ] *Check Calendar*. Look at company calendar for the upcoming 2 weeks;
add items to your todo list if needed.

2. [ ] Find relevant tasks: What are my sprint goals and quarterly goals?
- What is assigned to me in Jira /for this sprint/?
- Any upcoming deadlines?
- Look at your Someday/Maybe list to see if there’s anything worth doing.
- get an overview about what you want to achieve in near future: your time
and energy are finite, tasks are not
- /Getting a sight of the forest can be very energizing and inspiring too,
while the endless trees can feel overwhelming or pointless./
- Relook some of the more recently processed tasks. Task priorities may change
as time progresses, and it is possible that with a huge onslaught of new
tasks, some important, older tasks may be left incubating. It’s also possible
that some tasks are no longer necessary.


3. [ ] Assign a [[https://radreads.co/10k-work/][dollar value]] to your work: $10 (low skill, not important), $100, $1k, and $10k (high skill, prized effort).

The Zen To Done system recommends scheduling your Most Important Tasks ($10k)
on your calendar each week so that by the end of the week you have completed
something of significance. It ensures that the more important things get
done.


4. [ ] To ensure the week is doable, add efforts to tasks for the week
then ensure the effort estimate is actually realistic. Also check each
day and ensure it’s realistic!

- [ ] Look at daily agenda view for the next week and make sure it’d doable and not
overloaded! I don’t want to keep pushing things since my days are unrealistic!


5. [ ] Decide your tasks for the week and time block your calendar.

*Focus on important tasks! Not low priority no-one-cares 'fun' efforts!*

*Embrace trade-offs.* You can’t do it all. Realize that when you’re
choosing to do one task, you’re saying `no` to many other tasks. And
                that’s a good thing

Finally, schedule time on your calendar to work on your tasks. This is
called [[https://dansilvestre.com/time-blocking/][time blocking]]. Set alerts for critical tasks.
- Look at all items with a deadline in the next month:
Are they realistically broken down into doable tasks and scheduled?


6. [ ] Study the next week’s agenda: look at any important scheduled tasks or
deadlines, and decide whether any preparatory work will need to be done.


/By [[https://dansilvestre.com/weekly-planning/][planning your week]] in advance, you prevent distractions from ruining your
day. You remain focused on your most important tasks./
"))

) ;; end

( progn

    (defun wr--insert-promise-checklist ()
      "Insert the final wrap-up: lint, commit, validate, publish, save, conclude.
The lint-and-commit prompts ride along inside Wrap-up's body — no
separate \"Closing up last week\" wrapper required.  Step 2 offers
an advisory dry-run of `wr-validate-week' — pressing Publish re-runs
it as a hard guard, so the dry-run is purely a convenience for
catching un-schedulable weeks while still editing."
      (wr--goto-review-heading)
      (my/org-insert-tree "Wrap-up \t\t\t :private: "
        :body (concat
                                    (wr--commit-lint-body)
                                    (lf-string "

1. Edit the sections above
2. [[elisp:(wr-validate-week)][🧪 Validate the week — dry-run]]
3. [[elisp:(wr--publish-promise)][📤 Publish to #standups]]
4. Press “C-x C-s” then “C-x g” and if that looks good, commit!
5. + [ ] ⁉️ [[elisp:(shell-command-to-string \"git add .; git commit -m 'End Weekly Review'\")][Click to commit all the changes /after/ the review]]
6. Press “C-c C-c” to conclude this capture!
"))))


    
    (defun wr--insert-weekly-promise ()
      "Insert the Weekly Promise section: Completed, In Progress, Planned, Impediments.
Each section emits its heading + a placeholder token immediately;
the network-dependent ticket lists backfill once the async
fetches kicked off by `--ensure-full-fetch' and
`--fetch-done-items-async' settle.  No spin-waiting — buffer
becomes interactive in <200ms."

      (wr--goto-review-heading)
      (my/org-insert-tree "Monday Standup"
        :DESCRIPTION "This will be automatically copy-pasted to '* Standups' upon publish."
        :body (format "1. ? \n2. ? \n3. ?\n\n\n%s" (wr--since-last-week-line)))
      (message "  ✅ Weekly Review: emitting Completed placeholder…")
      (wr--insert-completed)
      (message "  🔨 Weekly Review: emitting In Progress placeholder…")
      (wr--insert-in-progress)
      (message "  🚧 Weekly Review: emitting Impediments placeholder…")
      (wr--insert-impediments)
      (message "  📆 Weekly Review: emitting Planned placeholders…")
      (wr--insert-planned)
      (wr--insert-promise-checklist)
      ;; If every fetch has *already* resolved by now (unlikely but
      ;; possible on a hot cache or a near-instant network), backfill
      ;; immediately so the user never sees a placeholder for a fetch
      ;; whose data is already in hand.
      (wr--try-render-all))


    (defun wr--insert-l5-check ()
      "Insert the L5 senior-engineer competency self-check.
A gentle, structured self-check across four dimensions — the
fourth (\"Am I getting happier?\") is the daily-scores trend table,
folded in here so that growth and well-being live in one mental
space (both are *self-mirror* exercises)."
      (wr--goto-review-heading)
      (my/org-insert-tree "Am I growing as a senior engineer, L5? \t\t\t:private:"
        :body "
1. 🏗️ *Ownership*: Did I take responsibility for something beyond
my immediate task? (unowned work, tech debt, test gaps, a
design doc, a code review for someone outside my team)


2. 🧑‍🏫 *Collaboration*: Did I help another engineer learn something,
or unblock them? (pairing, review feedback, a Slack explanation)


3. 📐 *Scope*: Am I independently driving a project or feature
through its full lifecycle? (design → implement → test → ship)


4. 😊 *Am I getting happier?* — daily-scores trend for the past week:
"
        (-let [start (point)]
          (insert (my/get-table-of-daily-scores-for-last-week))
          (center-region start (point)))
        (insert "\n")))


    (defun wr--wrap-up ()
      "Finalise the review: update statistics cookies, record the week, celebrate."
      (org-update-statistics-cookies 'all)
      ;; Sections restore point to the review heading, so insert the closing
      ;; line at end-of-buffer --- not wherever the last section left point
      ;; (which is the heading line, where a bare insert would land it above
      ;; the whole review).
      (goto-char (point-max))
      (insert "\nSay, \"Today, my purpose was to have fun and do a good job at work! I did it! (｡◕‿◕｡)\"")
      (wr--record-week)
      (message "Review complete! 🎉 To journal is to live!"))


    
    ;; =======================================================================
    ;; Weekly Review -- capture template (the readable orchestration)
    ;; =======================================================================

    ;; "r"eview for the "w"eek
    ;;
    ;; Reflect on what went well and what could have gone better. Update your
    ;; to-do and projects list. Remove unimportant tasks and update your
    ;; calendar with any new relevant information.
    ;;
    ;; The weekly review is the planning counterpart to the daily
    ;; agenda's action orientation.  The daily view shows only
    ;; reviews-needed and my-needing-action — "what must I do today?"
    ;; Everything else surfaces here: WIP, please-review, todo,
    ;; assigned, jira-active.  This is where we assess priorities,
    ;; identify impediments, and plan the week ahead.
    ;;
    ;; `wr--ensure-full-fetch' runs at the very start of
    ;; the capture, kicking off three async fetches in parallel.
    ;; By the time we reach the Weekly Promise section, the cache
    ;; is populated and ready.
    ;;
    ;; Outstanding reviews belong here — not in daily standups.
    ;; Including them in the standup pings reviewers every day, which
    ;; trains them to tune it out, and clutters the standup with items
    ;; that aren't "what I did / what I'll do / what's blocking me."
    ;; Surfacing them once a week — at the start of the week — gives
    ;; reviewers a clean planning signal: "these changes need your
    ;; attention this week."  One well-timed ping is worth more than
    ;; five daily nags, and it frames the ask as collaborative
    ;; ("unblock me so we both make progress") rather than nagging.
    ;;
    ;; Why not automate posting via a Slack webhook?  Webhooks don't
    ;; honour Slack markdown — bold, links, and bullet lists render as
    ;; raw text — and `<@UXXXX>` @-mentions in webhook payloads don't
    ;; produce real notifications.  The result is ugly and silent.
    ;; Manual copy-paste into the Slack compose box is the only way to
    ;; get proper formatting and working @-mentions.
    (bind-key*
     "C-c r w"
     (def-capture "🔄 Weekly Review 😊"
                  "🌿 Reviews 🌱"
                  ;; tldr on "ts.el":
                  ;; Today           = (ts-format) ;; ⇒ "2025-05-26 16:46:52 -0400"
                  ;; Today + 10years = (ts-format (ts-adjust 'year 10 (ts-now)))
                  ;; Day of the week 2 days ago = (ts-day-name (ts-dec 'day 2 (ts-now))) ;; ⇒ "Saturday"
                  ;; "What day was 2 days ago, Saturday? What day will it be in 10 years and 3 months?"
                  ;; See https://github.com/alphapapa/ts.el, which has excellent examples.
                  ;; 😲 Nice human formatting functions too!
                  ;; ⟵ The heading template now embeds the cosmic-clock
                  ;; line `⏳ 〔% life ∣ % year ∣ % month ∣ % week ∣ % day〕'
                  ;; *inside* the template string itself, so it lands in
                  ;; the heading body — not at point-min.  This primes
                  ;; the memento-mori framing ("life is finite, what
                  ;; matters?") before any reflection runs.
                  (wr--heading) ;; ⟵ This first argument is a template STRING!
                  ;; Capture buffer for async callbacks to find their
                  ;; placeholder tokens.  Pinned at orchestration time
                  ;; before any fetch fires.
                  (setq wr--capture-buffer (current-buffer))
                  ;; Kick off ALL FOUR fetches in parallel — three
                  ;; Gerrit/Jira queries via `--ensure-full-fetch' and
                  ;; the Done-this-week curl via the async variant.
                  ;; Each callback hits `--try-render-all' which fills
                  ;; whichever section now has all its inputs ready.
                  ;; Firing them up-front lets them settle *while* the user
                  ;; answers the questionnaire, so the Promise section is
                  ;; ~instant by the time we reach it.
                  (setq wr--done-items-cache 'pending)
                  (wr--ensure-full-fetch)
                  (wr--fetch-done-items-async
                   (lambda (items)
                     (setq wr--done-items-cache (or items '()))
                     (wr--try-render-all)))
                  (message "📝 Weekly Review: prompting for life scores…")
                  (wr--insert-life-scores)
                  (end-of-buffer)
                  ;; Start with something light — post to #social before
                  ;; diving into the heavier reflection sections.
                  (message "🎉 Weekly Review: posting #social fortune…")
                  (wr--insert-social-reminder)
                  (message "🎯 Weekly Review: inserting L5 self-check…")
                  (wr--insert-l5-check)
                  (message "📦 Weekly Review: building Weekly Promise (Completed → In Progress → Impediments → Planned + next-week plan)…")
                  (wr--insert-weekly-promise)
                  (message "🏁 Weekly Review: wrapping up…")
                  (wr--wrap-up)
                  (beginning-of-buffer)
                  ;; See only overview
                  (org-cycle)
                  (org-cycle)
                  ;; Harden every privacy-separator line: read-only +
                  ;; dim grey face.  Run *after* the final `org-cycle'
                  ;; so Org's fontifier doesn't clobber our face.
                  (wr--lock-privacy-separator)))

) ;; end

( progn

    (defun my/get-table-of-daily-scores-for-last-week ()
      (thread-last
        (org-ql-query
          ;; Called with point at the start of each note (ie Org headline).
          :select (lambda ()
                    (list
                     (ts-format "%A %Y-%m-%d" (ts-parse-org (org-entry-get nil "CREATED")))
                     (org-entry-get nil "DailyScore")))
          :from org-agenda-files
          ;; Daily Reviews Created in Last Week
          :where   '(and (tags "Daily") (tags "Review") (ts :from -5)))
        (cons '("Date" "Daily Score"))
        my/pp-list-of-lists-as-table
        (concat "Daily Scores for last week \n\n")))


    (defun my/pp-list-of-lists-as-table (lol &optional justify min-cell-width columns)
      "Convert a list of lists to a pretty `table.el’ table, editable with ⌘-e."
      (let ((buf (get-buffer-create "*org-tb*")))
        (with-current-buffer buf
          (erase-buffer)
          (mapcar (lambda (x)
                    (mapcar (lambda (y) (insert (format "%s&" y))) x)(insert "\n")) lol)
          (table-capture 1 (point-max) "&" "\n" justify min-cell-width columns)
          (buffer-substring-no-properties (point-min) (point-max)))))
    ;;
    ;; (my/pp-list-of-lists-as-table '((Abc Def "xyz") (1 1 X1) (2 4 X2) (3 9 X3) (4 16 X4)))
    ;;

) ;; end

(defun wr--jira-tickets-clocked-in-range (start-date end-date)
  "Return alist of (TICKET . ((heading . STR) (minutes . N)
 (effort-minutes . M) (entries . LINES))).
Scans `org-default-notes-file' for CLOCK entries whose date falls
between START-DATE and END-DATE (inclusive, both \"YYYY-MM-DD\"
strings).  Groups by Jira ticket ID extracted from ancestor
headings using `my\\jira-project-prefixes'.

`effort-minutes' is the `Effort' property on the Jira ancestor
heading itself — the ticket-level estimate — parsed as minutes
via `my/standup-from-schedule--effort-total-mins'.  Effort on
`:Task:'-tagged descendants is deliberately ignored here: those
per-day scaffolds exist for daily timeboxing, not for the
weekly estimate-vs-actual comparison.  Zero when no Effort
property is set.

ISO date strings compare lexicographically, so a simple
`string<' / `string=' pair gives correct date ordering."
  (let* ((prefix-alt (mapconcat #'identity my\jira-project-prefixes "\\|"))
         (jira-re (format "\\(%s\\)-[0-9]+" prefix-alt))
         ;; Match any CLOCK line and capture its date.
         (clock-re "CLOCK: \\[\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)")
         result)
    (with-current-buffer (find-file-noselect org-default-notes-file)
      (org-with-wide-buffer
       (goto-char (point-min))
       (while (re-search-forward clock-re nil t)
         (let ((date (match-string 1)))
           (when (and (not (string< date start-date))
                      (not (string< end-date date)))
             ;; Grab the clock line before moving to the heading.
             (let ((clock-line (string-trim
                                (buffer-substring-no-properties
                                 (line-beginning-position)
                                 (line-end-position)))))
               (save-excursion
                 (org-back-to-heading t)
                 (let ((heading (org-get-heading t t t t))
                       ticket)
                   ;; Walk up ancestor headings until we find a Jira ID.
                   (while (and (not (string-match jira-re heading))
                               (org-up-heading-safe))
                     (setq heading (org-get-heading t t t t)))
                   (when (string-match jira-re heading)
                     (setq ticket (match-string 0 heading))
                     (let* ((minutes
                             (if (string-match "=> +\\([0-9]+\\):\\([0-9]+\\)" clock-line)
                                 (+ (* 60 (string-to-number (match-string 1 clock-line)))
                                    (string-to-number (match-string 2 clock-line)))
                               0))
                            (existing (assoc ticket result)))
                       (if existing
                           (let ((info (cdr existing)))
                             (cl-incf (alist-get 'minutes info) minutes)
                             (push clock-line (alist-get 'entries info)))
                         ;; First encounter: read ticket-level Effort
                         ;; from the Jira ancestor heading (point is
                         ;; already there after the ancestor-walk above).
                         (let* ((effort-str (org-entry-get nil "Effort"))
                                (effort-minutes
                                 (or (and effort-str
                                          (my/standup-from-schedule--effort-total-mins
                                           (list (list heading effort-str))))
                                     0)))
                           (push (cons ticket
                                       `((heading . ,heading)
                                         (minutes . ,minutes)
                                         (effort-minutes . ,effort-minutes)
                                         (entries . (,clock-line))))
                                 result)))))))))))))
    (nreverse result)))

(defun wr--validate-week-remaining-weekdays ()
  "Return (DATE DAY-NAME) pairs for today through Friday.
DATE is a \"YYYY-MM-DD\" string; DAY-NAME is \"Mon\", \"Tue\", etc.
Saturday and Sunday are skipped.  Returns nil on Sat/Sun — the
weekend has nothing left to validate.

Today is *included* — a Monday weekly-review eats ~2h, plus a
team meeting and a 1:1 typically consume another ~2.5h, leaving
Monday itself the day most likely to quietly overcommit.  The
day-sanity checks run against whatever hours remain on the
clock, not a fresh 8-hour budget, so an already-clocked Monday
is held to the same standard as any other weekday."
  (let ((results '())
        (one-day (* 24 60 60)))
    (dotimes (i 5)
      (let* ((time (time-add (current-time) (* i one-day)))
             (dow  (string-to-number (format-time-string "%u" time))))
        ;; %u: Monday=1 … Sunday=7.  Skip Sat (6) and Sun (7).
        (when (<= dow 5)
          (push (list (format-time-string "%Y-%m-%d" time)
                      (format-time-string "%a" time))
                results))))
    (nreverse results)))

(defun wr--validate-week-promise-ticket-ids ()
  "Return Jira IDs from the in-flight Weekly Review's promise subtrees.
Parses the *current buffer's* In Progress and Planned sections —
the tightest possible feedback loop: what the user literally just
typed into the promise.  Reuses `wr--extract-jira-ids'
for extraction so the accepted project prefixes stay in sync with
the accountability machinery."
  (let ((section-res '("^\\*+ .*🔨 In Progress"
                       "^\\*+ .*📆 Planned"))
        (ids '()))
    (save-excursion
      (dolist (re section-res)
        (goto-char (point-min))
        (when (re-search-forward re nil t)
          (let ((beg (point))
                (end (save-excursion (org-end-of-subtree t t))))
            (setq ids (append ids
                              (wr--extract-jira-ids beg end)))))))
    (delete-dups ids)))

(defun wr--validate-week-ticket-is-scheduled-p (ticket day-data)
  "Return non-nil when TICKET appears in any day's headings.
DAY-DATA is an alist of (DATE . (:all-headings (...) ...)) as
built by `wr-validate-week'.  Matching is case-insensitive and
word-bounded, so BUG-4 does not match BUG-42."
  (let ((re (concat "\\b" (regexp-quote (upcase ticket)) "\\b")))
    (cl-some (lambda (entry)
               (cl-some (lambda (h) (string-match-p re (upcase h)))
                        (:all-headings (cdr entry))))
             day-data)))

(defun wr--validate-week-day-sanity-checks (day-label all-headings all-items public-items)
  "Per-day sanity checks for a remaining weekday.
DAY-LABEL is a \"Tue 2026-04-22\"-style string used to prefix
`user-error' messages.  Mirrors
`my/standup-from-schedule--sanity-checks' except:
  • deep-work floor is 3h (not 4h), because reviews & rework will
    eat time we cannot predict in advance;
  • the review-allocation check is axed — future-day reviews can't
    be known until someone actually requests one.
Every failed check fires `user-error' immediately.  On success,
returns a plist with :deep-str and :total-str."
  (let ((tag (format "[%s] " day-label)))
    ;; 1. Every item must have an effort estimate.
    (when-let* ((offender (cl-find-if (lambda (it) (not (1 it))) all-items)))
      (let ((marker (3 offender)))
        (when marker
          (switch-to-buffer (marker-buffer marker))
          (goto-char marker)
          (org-reveal)))
      (user-error "%sAdd an effort estimate to \"%s\" then try again"
                  tag (car offender)))
    ;; 2. No more than 5 public items.
    (when (> (length public-items) 5)
      (user-error "%s%d standup items -- trim to 5 or fewer so you can actually honour your commitments"
                  tag (length public-items)))
    (let* ((deep-mins  (my/standup-from-schedule--effort-total-mins public-items))
           (total-mins (my/standup-from-schedule--effort-total-mins all-items))
           (deep-str   (my/standup-from-schedule--effort-total public-items))
           (total-str  (my/standup-from-schedule--effort-total all-items)))
      ;; 3. Total effort must not exceed 8 hours.
      (when (and total-mins (> total-mins 480))
        (user-error "%sYou have %s total effort scheduled -- reconsider your life!"
                    tag total-str))
      ;; 4. Deep work must be at least 3 hours (vs 4h for today).
      (when (and deep-mins (< deep-mins 180))
        (user-error
         (concat "%sOnly %s of deep work? Reviews and rework will eat time; "
                 "this day needs at least 3h of deep work scheduled to be doable.")
         tag deep-str))
      ;; COMMENTED OUT: I just have this scheduled as a recurring event
      ;; 5. Is standup planning scheduled?
      ;; (unless (cl-some (lambda (h) (string-match-p "Daily Standup Planning" h))
      ;;                  all-headings)
      ;;   (user-error
      ;;    (concat "%sNo standup planning scheduled!\n\n"
      ;;            "Actually take into account planning time — e.g. 1 hour. "
      ;;            "Respond to emails, update status, reply to Slack, "
      ;;            "check on waiting tasks. Admin is part of the job, "
      ;;            "a critical part! Otherwise you could go fast, "
      ;;            "but go fast in the wrong direction.")
      ;;    tag))
      ;; 6. Is lunch & prayer scheduled?
      (unless (cl-some (lambda (h) (string-match-p "Lunch.*Prayer\\|Prayer.*Lunch" h))
                       all-headings)
        (user-error "%sNo Lunch & Prayer scheduled! You are a human, not a machine."
                    tag))
      (list :deep-str deep-str :total-str total-str))))

(defun wr--validate-week-gcal-missing-by-day (day-data)
  "Return ((DATE DAY-NAME) . ((TITLE START END) ...)) for missing events.
DAY-DATA is an alist of (DATE . (:day-name D :public-items P ...))
as built by `wr-validate-week'.  For each day, fetch calendar
events via `my/standup-from-schedule--gcal-events-range' and
diff against that day's public org headings using the same
substring-match logic as `--gcal-crosscheck'.  Days with no
missing events are omitted from the returned alist."
  (when day-data
    (let* ((dates (mapcar #'car day-data))
           (start (car dates))
           ;; gcalcli's `agenda END' is exclusive — ask for one day past Friday.
           (end   (format-time-string
                   "%Y-%m-%d"
                   (time-add
                    (date-to-time (concat (-1 dates) "T00:00:00"))
                    (* 24 60 60))))
           (events (my/standup-from-schedule--gcal-events-range start end))
           results)
      (dolist (entry day-data)
        (let* ((date         (car entry))
               (plist        (cdr entry))
               (day-name     (:day-name plist))
               (public-items (:public-items plist))
               (headings     (mapcar (lambda (it) (downcase (car it)))
                                     public-items))
               (day-events   (cl-remove-if-not
                              (lambda (ev) (equal (:date ev) date))
                              events))
               missing)
          (dolist (ev day-events)
            (let ((title (:title ev)))
              (unless (or (null title)
                          (string-match-p "\\`\\(?:Busy\\|Home\\|Office\\|OOO\\|OOO.*\\|.* OOO.*\\)\\'" title)
                          (cl-some
                           (lambda (h)
                             (or (string-match-p (regexp-quote (downcase title)) h)
                                 (string-match-p (regexp-quote h) (downcase title))))
                           headings))
                (push ev missing))))
          (when missing
            (push (cons (list date day-name) (nreverse missing)) results))))
      (nreverse results))))

(defun wr--validate-week-open-missing-events-buffer (missing-by-day)
  "Render MISSING-BY-DAY in *Unscheduled Calendar Events*.
MISSING-BY-DAY has the shape produced by
`wr--validate-week-gcal-missing-by-day'.  Idempotent: re-running
erases and regenerates the buffer.  Does nothing when
MISSING-BY-DAY is nil."
  (when missing-by-day
    (let ((buf (get-buffer-create "*Unscheduled Calendar Events*")))
      (with-current-buffer buf
        (setq buffer-read-only nil)
        (erase-buffer)
        (insert "#+title: Unscheduled Calendar Events\n"
                "Events on your public calendar with no matching org task.\n"
                "Capture what matters; the rest is noise.\n\n")
        (dolist (entry missing-by-day)
          (let* ((date     (0 (car entry)))
                 (day-name (1 (car entry)))
                 (events   (cdr entry)))
            (insert (format "* %s %s\n" day-name date))
            (dolist (ev events)
              (let ((title (:title ev))
                    (start (:start ev)))
                (insert (if start
                            (format "  - %s %s\n" start title)
                          (format "  - (all-day) %s\n" title)))
                (insert "    [[elisp:(org-capture nil \"t\")][📝 Capture as TODO]]\n")))
            (insert "\n")))
        (goto-char (point-min))
        (org-mode)
        (setq buffer-read-only t))
      (display-buffer buf))))

(defun wr--validate-week-in-flight-p ()
  "Return non-nil iff the current buffer is an in-flight Weekly Review.
Checks for an org-mode buffer containing both a Weekly Review root
heading and the 🔨 In Progress section that only that template
generates.  Without both markers we'd silently parse an empty
promise list and green-light anything."
  (and (derived-mode-p 'org-mode)
       (save-excursion
         (goto-char (point-min))
         (and (re-search-forward "^\\* Weekly Review & Weekly Resolution"
                                 nil t)
              (re-search-forward "^\\*+ .*🔨 In Progress" nil t)))))

(defun wr-validate-week ()
  "Validate that the rest of this week is actually doable.
Checked for each remaining weekday (today → Friday):
  • daily sanity checks — effort estimates, ≤ 5 items, ≤ 8h total,
    ≥ 3h deep work, standup planning, Lunch & Prayer
    (see `wr--validate-week-day-sanity-checks');
  • every In-Progress / Planned ticket from the in-flight Weekly
    Promise is scheduled on some remaining weekday;
  • every public-calendar event has a matching org task.
Missing calendar events pop up in `*Unscheduled Calendar Events*';
everything else fires `user-error' on the first violation.

Must be invoked from an in-flight Weekly Review buffer —
`--promise-ticket-ids' parses the current buffer and would
silently return nil elsewhere, green-lighting un-scheduled work.

Called automatically at the top of
`wr--publish-promise' as a fail-closed guard, and
exposed as an advisory command (M-x wr-validate-week) via the
Weekly Review's wrap-up checklist."
  (interactive)
  (unless (wr--validate-week-in-flight-p)
    (user-error
     "wr-validate-week must be run from the in-flight Weekly Review buffer"))
  (let ((remaining (wr--validate-week-remaining-weekdays)))
    (if (null remaining)
        (message "Nothing left of the week to validate — enjoy your weekend!")
      ;; 1. Collect per-day data in one pass.
      (let (day-data summaries)
        (dolist (pair remaining)
          (let* ((date      (0 pair))
                 (day-name  (1 pair))
                 (all       (my/standup-from-schedule--collect-items-on date))
                 (public    (cl-remove-if #'caddr all))
                 (headings  (my/standup-from-schedule--all-headings-on date)))
            (push (cons date
                        (list :day-name     day-name
                              :all-items    all
                              :public-items public
                              :all-headings headings))
                  day-data)))
        (setq day-data (nreverse day-data))
        ;; 2. Per-day sanity checks — hard halts.
        (dolist (entry day-data)
          (let* ((date  (car entry))
                 (pl    (cdr entry))
                 (label (format "%s %s" (:day-name pl) date))
                 (checks (wr--validate-week-day-sanity-checks
                          label
                          (:all-headings pl)
                          (:all-items pl)
                          (:public-items pl))))
            (push (format "%s %s deep / %s total"
                          label
                          (or (:deep-str checks)  "0:00")
                          (or (:total-str checks) "0:00"))
                  summaries)))
        ;; 3. Promise-scheduling check — gather ALL missing, then error once.
        (let* ((promised (wr--validate-week-promise-ticket-ids))
               (missing  (cl-remove-if
                          (lambda (t-id)
                            (wr--validate-week-ticket-is-scheduled-p t-id day-data))
                          promised)))
          (when missing
            (user-error
             "Promised tickets not scheduled this week: %s — how will you honour the promise?"
             (string-join missing ", "))))
        ;; 4. Calendar crosscheck — hard halt.  A public calendar event
        ;; is a commitment colleagues already see; a promise that
        ;; silently conflicts with one is a promise to break.  Either
        ;; the meeting is real (schedule it) or it isn't (axe it from
        ;; the calendar).  Remote work rewards visibility — show up.
        (let ((missing-events (wr--validate-week-gcal-missing-by-day day-data)))
          (when missing-events
            (wr--validate-week-open-missing-events-buffer missing-events)
            (user-error
             (concat "Calendar events with no matching org task — see "
                     "*Unscheduled Calendar Events*.  Schedule each as "
                     "a task, or axe it from the calendar, then re-run."))))
        ;; 5. Success.
        (message "Week validated ✅ — %s"
                 (string-join (nreverse summaries) " | "))))))

(defvar wr--progress-pulse-last-shared nil
  "Timestamp (as from `current-time') of the last progress-pulse share.
Loaded from and saved to `wr--progress-pulse-timestamp-file'.")

(defconst wr--progress-pulse-timestamp-file
  (expand-file-name ".progress-pulse-timestamp" user-emacs-directory)
  "Dot-file storing the epoch of the last progress-pulse share.")

(defun wr--progress-pulse-load-timestamp ()
  "Load the last-shared timestamp from disk, or nil if absent."
  (when (file-exists-p wr--progress-pulse-timestamp-file)
    (condition-case nil
        (let ((epoch (string-to-number
                      (with-temp-buffer
                        (insert-file-contents wr--progress-pulse-timestamp-file)
                        (string-trim (buffer-string))))))
          (when (> epoch 0)
            (setq wr--progress-pulse-last-shared
                  (seconds-to-time epoch))))
      (error nil))))

(defun wr--progress-pulse-save-timestamp ()
  "Persist the current time as the last-shared timestamp."
  (setq wr--progress-pulse-last-shared (current-time))
  (with-temp-file wr--progress-pulse-timestamp-file
    (insert (number-to-string (floor (float-time wr--progress-pulse-last-shared))))))

;; Load on startup so the standup nudge has data.
(wr--progress-pulse-load-timestamp)

;; ——— Status lookup ——————————————————————————————————————————————

(defun wr--progress-pulse-ticket-status (ticket)
  "Return a display string for TICKET's status.
Cross-references `wr--cache' for open Gerrit/Jira items,
then falls back to git log (MERGED) or CLOCKED for meetings/epics."
  (if-let* ((tagged (wr--cache-items))
            (cell (--first (equal ticket (org-agenda-gerrit-item-jira (cdr it))) tagged)))
      (pcase (car cell)
        ('wip             "IN PROGRESS")
        ('please-review   "IN REVIEW")
        ('my-needing-action "NEEDS ACTION")
        ('assigned        "ASSIGNED")
        (_                "OPEN"))
    (if (and ticket
             (not (string-empty-p
                   (string-trim
                    (shell-command-to-string
                     (format "git -C %s log --author=\"Musa\" --since=\"14 days ago\" --format=\"%%h\" --no-merges --grep=%s"
                             (shell-quote-argument (expand-file-name my\work-dir))
                             (shell-quote-argument ticket)))))))
        "MERGED"
      "CLOCKED")))

;; ——— Core command ———————————————————————————————————————————————

(defun wr-progress-pulse (&optional days)
  "Generate a progress summary for the past DAYS days (default 7).
Shows tickets worked on with time, title, and Gerrit status.
Offers one-click copy-as-slack / copy-as-confluence / mark-shared."
  (interactive "P")
  (let* ((n (or days 7))
         (end-date (format-time-string "%Y-%m-%d"))
         (start-date (format-time-string
                      "%Y-%m-%d"
                      (time-subtract (current-time)
                                     (days-to-time n))))
         (tickets (wr--jira-tickets-clocked-in-range start-date end-date)))
    (if (null tickets)
        (message "No Jira tickets clocked in the past %d days." n)
      ;; Batch-fetch titles.
      (org-agenda-gerrit--fetch-jira-titles (mapcar #'car tickets))
      (let ((buf (get-buffer-create "*Progress Pulse*"))
            (total-minutes 0))
        (switch-to-buffer buf)
        (erase-buffer)
        (org-mode)
        ;; Header
        (insert (format "* Progress Pulse -- %s to %s\n\n" start-date end-date))
        ;; Ticket table
        (insert "** Tickets worked on\n\n")
        (dolist (entry tickets)
          (let* ((ticket (car entry))
                 (info (cdr entry))
                 (title (or (org-agenda-gerrit--get-jira-title ticket)
                            ('heading info)))
                 (minutes ('minutes info))
                 (hours (/ minutes 60))
                 (mins (% minutes 60))
                 (status (wr--progress-pulse-ticket-status ticket)))
            (cl-incf total-minutes minutes)
            (insert (format "- *%s* %s -- %s (%dh %02dm)\n"
                            ticket title status hours mins))))
        ;; Total
        (insert (format "\nTotal: %dh %02dm across %d tickets\n"
                        (/ total-minutes 60)
                        (% total-minutes 60)
                        (length tickets)))
        ;; Review activity (count items where we are reviewer, not author)
        (let ((tagged (wr--cache-items)))
          (when tagged
            (insert (format "\n** Review queue: %d changes awaiting my review\n"
                            (length tagged)))))
        ;; Action links
        (insert "\n** Actions\n\n")
        (insert "[[elisp:(progn (mark-whole-buffer) (my/copy-as-slack) (deactivate-mark))][Copy as Slack]]")
        (insert "  |  ")
        (insert "[[elisp:(progn (mark-whole-buffer) (my/copy-as-confluence) (deactivate-mark))][Copy as Confluence]]")
        (insert "  |  ")
        (insert "[[elisp:(progn (wr--progress-pulse-save-timestamp) (message \"Marked as shared.\"))][Mark as shared]]")
        (insert "\n")
        ;; Position at top
        (goto-char (point-min))))))

;; ——— Monday standup: please-review items ————————————————————————

(defun my/standup--insert-review-items (marker items)
  "Insert please-review ITEMS at MARKER in the standup buffer.
ITEMS is a list of `org-agenda-gerrit-item' structs (the please-review
Gerrit query result).  Highlights stale items (>5 days old)."
  (when items
    (let ((sorted (--sort
                   (< (or (org-agenda-gerrit-item-age it) most-positive-fixnum)
                      (or (org-agenda-gerrit-item-age other) most-positive-fixnum))
                   items)))
      (save-excursion
        (with-current-buffer (marker-buffer marker)
          (org-with-wide-buffer
           (goto-char marker)
           (insert "*Outstanding reviews (poke these people!):*\n")
           (dolist (item sorted)
             (let* ((age    (org-agenda-gerrit-item-age item))
                    (stale  (and age (> (- (float-time) age) (* 5 86400))))
                    (prefix (if stale "🔴 " "- "))
                    (jira   (org-agenda-gerrit-item-jira item))
                    (title  (org-agenda-gerrit-item-title item))
                    (url    (org-agenda-gerrit-item-tip-url item))
                    (line   (concat (if jira (org-agenda-gerrit--format-jira-link jira) "")
                                    (when (and jira title) " ")
                                    (or title "")
                                    (when url (format " [[%s][↗]]" url)))))
               (insert (format "%s%s\n" prefix line))))
           (insert "\n")))))))

;; ——— Standup nudge ——————————————————————————————————————————————

(defun wr--progress-pulse-maybe-remind ()
  "Show a macOS dialog if progress has not been shared in >4 days.
Called after the agenda opens during `my/standup'."
  (when (eq system-type 'darwin)
    (let* ((last (or wr--progress-pulse-last-shared '(0 0 0 0)))
           (elapsed-days (/ (float-time (time-subtract (current-time) last))
                            86400.0)))
      (when (> elapsed-days 4)
        (non-blocking-message-box
         :title "Progress Visibility"
         :content (format "Last sprint-doc update: %d days ago.\nRun C-c r p to generate a progress pulse."
                          (floor elapsed-days))
         :buttons '(:OK nil))))))

;; ——— Enhanced end-of-day ————————————————————————————————————————

;; my/end-of-day is now a thin alias — the progress pulse is a
;; separate command (C-c r p), not mixed into the Jira comment flow.
(defalias 'my/end-of-day #'my/end-of-day-jira-comments
  "End-of-day ritual: write and publish Jira comments for today's tickets.")

;; ——— Keybindings ————————————————————————————————————————————————

(bind-key* "C-c r p" #'wr-progress-pulse)
