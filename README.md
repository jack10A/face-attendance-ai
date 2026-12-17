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

![Admin dashboard](screenshots/admin-04-dashboard.png)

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

**Camera session.** Shows the week's log as a table. The buttons start the Python engine; they cannot show a camera feed inside the browser.

![Camera session](screenshots/admin-02-camera.png)

**Manual roll call.** One card per student, with a Present switch and an "Alert Parent" link that opens WhatsApp with the parent's number filled in. (The switches do not save right now, see [limitations](#known-limitations).)

![Manual roll call](screenshots/admin-03-manual.png)

**Class analytics.** Head-count tiles, a per-week trend, a present/absent pie, a 15-week heatmap per student, and a linear-regression view of attendance against marks.

![Analytics, lower half](screenshots/admin-05-dashboard-lower.png)

**Grades.** Absences, absence marks, punctuality marks and a status per student. Three absences is WARNING, four is WITHDRAWN. The red button scans the roster and emails everyone in those bands.

![Grades](screenshots/admin-06-grades.png)

**Security logs.** Every login, camera start and alert email is appended to `system_audit.log` with a timestamp and shown here.

![Audit log](screenshots/admin-07-logs.png)

**Login.** Split-screen card styled after the AASTMT portal.

![Admin login](screenshots/admin-01-login.png)

## The student portal

`student_app.R`. Students log in with their university ID and see their own record only.

<table>
<tr>
<td width="50%"><img src="screenshots/student-02-home.png" alt="Student home"></td>
<td width="50%"><img src="screenshots/student-03-details.png" alt="Attendance details"></td>
</tr>
<tr>
<td>Course cards, today's classes and the weekly timetable.</td>
<td>Per-course attended / absences / lates, plus the weekly log.</td>
</tr>
</table>

<table>
<tr>
<td width="50%"><img src="screenshots/student-04-performance.png" alt="Performance"></td>
<td width="50%"><img src="screenshots/student-05-grades.png" alt="Grades summary"></td>
</tr>
<tr>
<td>Cumulative attendance trend and the marks breakdown.</td>
<td>Status per course across the term.</td>
</tr>
</table>

![Student login](screenshots/student-01-login.png)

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

### `student_app.R` (the portal)

| Function | What it does |
| --- | --- |
| `get_student_history(course, student, current_week = 15)` | Builds the student's weekly log for one course and the attended / absence / late counts behind the status shown on the details and grades tabs. `current_week = 15` is the assumed term length. |
| `get_weekly_schedule()` | The timetable shown on the home tab, with today's classes highlighted. |

## Running it

R packages:

```r
install.packages(c("shiny", "shinydashboard", "tidyverse", "DT", "shinyWidgets",
                   "blastula", "shinyjs", "plotly", "rmarkdown", "knitr",
                   "kableExtra", "tinytex", "twilio"))
```

Python packages:

```bash
pip install opencv-python face_recognition dlib pandas numpy scipy SpeechRecognition
```

Two things you have to supply yourself, because they are not in the repo:

- `shape_predictor_68_face_landmarks.dat`, the dlib 68-point model (about 100 MB, download it from the dlib site). Without it `engine.py` exits immediately.
- `students/`, one photo per student, filename = the student's name as it appears in the roster. This is the face database.

Run the two apps from the project folder:

```r
shiny::runApp("app.R")          # admin dashboard, default login admin / admin123
shiny::runApp("student_app.R")  # student portal, log in with a student ID
```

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

- **The camera engine needs a lot to start.** OpenCV, dlib, `face_recognition`, the 68-point model file, a webcam, and photos in `students/`. On Windows it opens the camera through DirectShow. Without those, clicking LAUNCH CAMERA writes the audit line and the engine exits with an import error. There is no browser-based fallback.
- **The login images are missing.** `www/back.jpg`, `www/logo.jpg` and `www/dr.jpg` are referenced but not in the repo, so the login panel renders as a plain gradient.
- **Manual roll call does not save.** The card grid renders, but flipping a Present switch throws inside `update_manual_attendance` (a row is bound to a frame with different columns) and the switch snaps back.
- **The PDF report cannot be generated.** The button needs `report.Rmd`, which is not in the repo, and a LaTeX install (`tinytex::install_tinytex()`).
- **Admin credentials are hardcoded** as `admin` / `admin123` in `app.R`. There is no user table and no hashing. Change them before putting this anywhere reachable.
- **The "At Risk" tile is fixed text.** It reads "Check" rather than a count of at-risk students.
- **Absences depend on the week you select.** `Absences = selected week - weeks present`, so a course with gaps in its log shows absences that never happened. The student portal assumes a 15-week term.
- **The heatmap legend says "Gray: Absent"** while absent cells are drawn red.
- **The admin login card is the student card.** It is titled "Student Portal" and asks for a Registration Number and a Pin Code, which is where the admin username and password go.
- **The prediction chart is illustrative.** It fits a linear regression on a dozen students, so the slope means little; the axis even runs below zero.
