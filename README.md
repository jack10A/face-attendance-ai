<div align="center">

# Face Attendance AI

**Face recognition, QR codes and voice commands for classroom attendance, with an R Shiny dashboard for the instructor and a portal for students. The dashboard itself is branded "Smart Attendance".**

![R](https://img.shields.io/badge/R-4.5-276DC3?logo=r&logoColor=white)
![Shiny](https://img.shields.io/badge/Shiny-dashboard-1f65b5)
![Python](https://img.shields.io/badge/Python-3.10-3776AB?logo=python&logoColor=white)
![OpenCV](https://img.shields.io/badge/OpenCV-5C3EE8?logo=opencv&logoColor=white)
![dlib](https://img.shields.io/badge/dlib-68--point_landmarks-333333)
![status](https://img.shields.io/badge/status-course_project-lightgrey)

</div>

A Python camera engine marks attendance from faces, QR codes or a voice command and writes it to a CSV. Two R Shiny apps sit on top of that CSV: an admin dashboard (camera session, manual roll call, analytics, grades, audit log) and a student portal (schedule, attendance details, performance, grades). No database is involved. Everything is files on disk, which is why the whole thing runs from a folder.

![Admin dashboard](screenshots/admin-04-dashboard-v2.png)

## Contents

- [How it fits together](#how-it-fits-together)
- [The admin dashboard](#the-admin-dashboard)
- [The student portal](#the-student-portal)
- [Most important functions](#most-important-functions)
- [Running it](#running-it)
- [Demo data used for the screenshots](#demo-data-used-for-the-screenshots)
- [Known limitations](#known-limitations)

## How it fits together

```
app.R  ──system("python engine.py <course> <week>")──▶  engine.py ──▶ data/<course>.csv
  │                                                        ▲
  └── reads student_db.csv (roster) + data/*.csv ──────────┘
student_app.R ── reads the same student_db.csv and data/*.csv
```

The dashboard never talks to the camera directly. Clicking **LAUNCH CAMERA** or **Voice Command** shells out to `engine.py`, which opens its own OpenCV window, recognises people, appends to `data/<course>.csv`, and exits. The dashboard then reloads that CSV. One CSV row = one student, one week: name, date, arrival time, departure time, week number, confidence, status.

## The admin dashboard

`app.R`. Log in, pick a course and a week in the sidebar, and every tab follows that selection.

**Camera session.** Shows the week's log as a table. The buttons start the Python engine; they cannot show a camera feed inside the browser. Before starting anything the app checks the Python interpreter, `cv2`, `face_recognition` and the landmark model, and if one is missing it opens a dialog that names what is missing instead of failing with a traceback:

![Camera session](screenshots/admin-02-camera-v2.png)

![Camera blocked dialog](screenshots/admin-08-camera-blocked-v2.png)

**Manual roll call.** One card per student, with a Present switch and an "Alert Parent" link that opens WhatsApp with the parent's number filled in. Flipping a switch writes that student's row straight into `data/<course>.csv` as a manual entry with the current time, and the card's top border and the count follow it. The grid is 4 across on a wide screen and reflows down to 1 on a phone.

![Manual roll call](screenshots/admin-03-manual-v2.png)

**Class analytics.** Head-count tiles, a per-week trend, a present/absent pie, a 15-week heatmap per student, and a linear-regression view of attendance against marks.

![Analytics, lower half](screenshots/admin-05-dashboard-lower-v2.png)

**Grades.** Absences, absence marks, punctuality marks and a status per student. Three absences is WARNING, four is WITHDRAWN. The red button scans the roster and emails everyone in those bands.

![Grades](screenshots/admin-06-grades-v2.png)

**Security logs.** Every login, camera start and alert email is appended to `system_audit.log` with a timestamp and shown here.

![Audit log](screenshots/admin-07-logs-v2.png)

**Login.** A split-screen card labelled **Admin Login**, with a Username and a Password field and the department mark on the gradient panel.

![Admin login](screenshots/admin-01-login-v2.png)

## The student portal

`student_app.R`. Students log in with their university ID and see their own record only.

<table>
<tr>
<td width="50%"><img src="screenshots/student-02-home-v2.png" alt="Student home"></td>
<td width="50%"><img src="screenshots/student-03-details-v2.png" alt="Attendance details"></td>
</tr>
<tr>
<td>Course cards, today's classes and the weekly timetable.</td>
<td>Per-course attended / absences / lates, plus the weekly log.</td>
</tr>
</table>

<table>
<tr>
<td width="50%"><img src="screenshots/student-04-performance-v2.png" alt="Performance"></td>
<td width="50%"><img src="screenshots/student-05-grades-v2.png" alt="Grades summary"></td>
</tr>
<tr>
<td>Cumulative attendance trend and the marks breakdown.</td>
<td>Status per course across the term.</td>
</tr>
</table>

![Student login](screenshots/student-01-login-v2.png)

## Most important functions

### `engine.py` (the part that actually looks at people)

| Function | What it does |
| --- | --- |
| `load_encodings_robust()` | Turns every photo in `students/` into a 128-value face encoding (`num_jitters=50`, `model='large'`) and caches the result in `data/encodings_jitter.pickle` together with the file list, so adding or removing a photo rebuilds the cache and nothing else does. Photos with no detectable face are skipped instead of crashing the run. |
| `start_camera(course, week)` | The main loop. It checks for a QR code first because that is the cheapest path, then runs dlib's detector and 68-point predictor, checks liveness, compares the face against the cached encodings, and draws boxes and names on the frame. A `VoiceListener` thread can shut the window from speech. |
| `log_csv(name, course, week, conf)` | The only writer of attendance. First sighting in a week writes a row with `Status = Present` and the arrival time; seeing the same person again updates `DepartureTime` instead of adding a second row. It retries the CSV read three times because the dashboard may be reading the same file. |
| `eye_aspect_ratio(eye)` | The blink measure used for liveness: two vertical eye distances averaged over the horizontal one. Below `EYE_AR_THRESH` for `EYE_AR_CONSEC_FRAMES` frames counts as a blink, which is what separates a real face from a printed photo. |
| `authenticate_doctor()` | Face-based admin login. If the best match contains `DOCTOR` or `JACK` it writes `auth_token.txt`, and the dashboard treats the presence of that file as a successful login. |
| `VoiceListener` (and `trigger.py`) | Background speech recognition. `trigger.py` listens for four seconds and exits `0` for "open / start / launch", `2` for "close / stop / exit / quit", so the caller can branch on the exit code. |

### `app.R` (the dashboard)

| Function | What it does |
| --- | --- |
| `get_roster_data()` | Reads `student_db.csv` with every column as text (this is what stops university IDs from being rounded into scientific notation), auto-detects which columns hold name, ID, email and phone, and reduces the phone number to digits so it can be dropped into a `wa.me` link. |
| `get_stats()` | The grades engine. Per student: present count, late count (arrival after 13:00), `Absences = current week - present`, absence marks (5 / 4 / 2.5 / 0), punctuality marks (5 minus 0.5 per late, floored at 0) and a status of Active, WARNING or WITHDRAWN. |
| `update_manual_attendance()` | Adds or removes a single manual row for one student in one week. Status is written as `Manual Entry` so manual and camera records stay distinguishable. |
| `send_alert_email()` | Composes and sends the WARNING (3 absences) and WITHDRAWN (4+) mail through `blastula` over Gmail SMTP, and returns `FALSE` instead of throwing when the address is junk or the SMTP env vars are missing. |
| `log_action()` | Appends one timestamped line to `system_audit.log`. Every login, camera start and email goes through it, which is what the Security Logs tab displays. |
| `load_master_data()` / `loadCameraData()` | Reactive reads of `data/<course>.csv`. The camera, manual, dashboard and grades tabs all read the same `masterData()` value, so a refresh in one place updates all of them. |

### `report.Rmd` (the downloadable report)

An rmarkdown document that takes the course, the week, the log and the at-risk list as parameters and prints three tables: the week's attendance, per-student totals for the term, and everyone in the WARNING or WITHDRAWN band. `app.R` calls it with `rmarkdown::render()` when **Download Report** is pressed.

### `student_app.R` (the portal)

| Function | What it does |
| --- | --- |
| `get_student_history(course, student, current_week = 15)` | Builds the student's weekly log for one course and the attended / absence / late counts behind the status shown on the details and grades tabs. `current_week = 15` is the assumed term length. |
| `get_weekly_schedule()` | The timetable shown on the home tab, with today's classes highlighted. |

## Running it

Everything both apps need is declared in the repo. From the project folder:

```bash
pip install -r requirements.txt      # Python side: engine.py and trigger.py
Rscript install.R                    # R side: both Shiny apps
cp .Renviron.example .Renviron       # then fill in the login, and SMTP if you want email
python scripts/fetch_landmarks.py    # the 100 MB dlib model, not committed
```

`requirements.txt` includes PyAudio, which is what opens the microphone for the voice path, and it notes the system packages `dlib` needs before pip can build it (CMake plus the C++ build tools on Windows, `build-essential` and `cmake` on Debian). `.Renviron.example` lists every environment variable the app reads, with a line on what each one does.

Two things you have to supply yourself, because they are not in the repo:

- `shape_predictor_68_face_landmarks.dat`, the dlib 68-point model (about 100 MB). `scripts/fetch_landmarks.py` downloads it from dlib and unpacks it into the project folder. Without it `engine.py` exits immediately.
- `students/`, one photo per student, filename = the student's name as it appears in the roster. This is the face database; `students/README.md` has the naming rule.

Run the two apps from the project folder:

```r
shiny::runApp("app.R")          # admin dashboard
shiny::runApp("student_app.R")  # student portal, log in with a student ID
```

The admin login comes from the environment, so set it in `.Renviron` rather than editing `app.R`:

```
ATTENDANCE_ADMIN_USER=your_username
ATTENDANCE_ADMIN_PASS=your_password
ATTENDANCE_PYTHON=python3     # optional, the interpreter used for engine.py
```

If those are unset the app falls back to `admin` / `admin123` and shows a warning on the dashboard the whole time it is running on the default, plus a line in the audit log. Set them.

The **Download Report** button renders `report.Rmd` through rmarkdown and saves an HTML report for the course and week you have selected (the weekly log, per-student totals and the at-risk list). It needs `rmarkdown`, `knitr` and `kableExtra`; it does not need LaTeX.

`www/` holds the three images the login screens use (`back.jpg`, `logo.jpg`, `dr.jpg`). They are placeholders drawn for this repo, not the original artwork, so swap them for the real ones if you have them.

Run the camera engine on its own, which is what the dashboard does for you:

```bash
python engine.py "Intro to AI" 8
```

Email alerts need `SMTP_EMAIL` and `SMTP_PASSWORD` set in the environment.

## Demo data used for the screenshots

Every screenshot above was taken against invented data, not the real roster. `demo/make_demo_data.py` generates 12 students with made-up names, IDs (`231000001`…) and `@student.example.edu` addresses, draws an initials avatar for each instead of a photo, and writes 15 weeks of attendance for three courses. To reproduce the screenshots, work in a **copy** of the folder and put the demo files in place there:

```bash
cp demo/student_db.csv student_db.csv
cp -r demo/data data
```

`student_db.csv` in this repository holds real student records. It is not used anywhere in the demo and none of it appears in the screenshots.

## Known limitations

These are real, measured against this code, not guesses:

- **The camera, QR and voice paths are not covered by this repo's own checks.** The author ran all three on his own machine with the full stack installed (a webcam, `opencv-python`, `dlib`, `face_recognition` and the 68-point model), and they work there. What this repository's own run and the screenshots above do not cover is any of that: they were taken in an environment with no webcam and none of those packages, so they show the dashboard, the CSV it reads and the dialog the app opens when the stack is missing. Nothing committed here re-runs a live recognition session, so the evidence in the repo is the app's failure path rather than a recording of a successful scan.
- **The engine still needs the full stack to work at all.** `opencv-python`, `dlib`, `face_recognition`, `SpeechRecognition`, `shape_predictor_68_face_landmarks.dat` (about 100 MB, not in the repo) and photos in `students/`, one per student named after the roster entry. On Windows it opens the camera through DirectShow. There is no browser camera feed.
- **The admin login is one shared password, not accounts.** The fallback pair `admin` / `admin123` sits in `app.R` so a fresh checkout starts at all, and the app warns on the dashboard for as long as that default is in use. Set `ATTENDANCE_ADMIN_USER` and `ATTENDANCE_ADMIN_PASS` in `.Renviron` to replace it. Either way it is a single username and password compared in plain text: no user table, no per-instructor login, no hashing, and anyone who can read the environment can read it.
- **The report is HTML, not PDF.** `report.Rmd` renders with `html_document`, so there is no PDF output and no LaTeX install. A PDF would mean changing the output format and installing a TeX distribution.
- **Switching a student off deletes their row for that week** rather than writing an absence. The manual grid can add a record and remove it, but it cannot store "marked absent" as its own status. Removal happens immediately and there is no undo in the UI.
- **Absences depend on the week you select.** `Absences = selected week - weeks present`, so a course with gaps in its log shows absences that never happened. The student portal assumes a 15-week term.
- **The prediction chart is illustrative.** It fits a linear regression on a dozen students, so the slope means little. The axes are labelled now and the range no longer runs below zero, but the fit is still only as good as the sample.
- **The login images are placeholders.** `www/back.jpg`, `www/logo.jpg` and `www/dr.jpg` exist now, so the panels render as designed, but they are generated stand-ins (a gradient, a monogram, a generic avatar), not the department's real artwork.
- **Email alerts need SMTP.** The Grades tab can email students in the WARNING and WITHDRAWN bands, but it needs `SMTP_EMAIL` and `SMTP_PASSWORD` in the environment, and invalid addresses are skipped rather than reported per student.
