"""Build the invented demo dataset used for the screenshots in the README.

Nothing here comes from the real student records: the names, IDs, emails and
phone numbers are made up, and the profile photos are generated initials
avatars, not photographs of people.

Writes, inside this demo folder:
    students/<Full Name>.jpg   one avatar per invented student
    data/<Course>.csv          attendance logs in the schema engine.py writes
"""
import csv
import os
import random
from datetime import date, timedelta

from PIL import Image, ImageDraw, ImageFont

HERE = os.path.dirname(os.path.abspath(__file__))

STUDENTS = [
    # name, id, absences out of 8 weeks, late arrivals
    ("Omar Hany Zaki", "231000001", 0, 0),
    ("Nour Ahmed Fahmy", "231000002", 1, 0),
    ("Youssef Tarek Ali", "231000003", 3, 1),
    ("Salma Hesham Mostafa", "231000004", 0, 2),
    ("Karim Adel Naguib", "231000005", 4, 0),
    ("Mariam Sherif Kamal", "231000006", 2, 0),
    ("Hassan Wael Sabry", "231000007", 5, 1),
    ("Dina Amr Fouad", "231000008", 1, 0),
    ("Tamer Ismail Rashad", "231000009", 3, 2),
    ("Aya Mahmoud Sobhy", "231000010", 0, 0),
    ("Bassel Nabil Amin", "231000011", 2, 1),
    ("Farida Osama Lutfi", "231000012", 4, 0),
]

COURSES = ["Intro to AI", "Advanced Statistics", "Mathematical foundation"]
WEEKS = 15
PALETTE = ["#4c78a8", "#54a24b", "#e45756", "#f58518", "#72b7b2", "#b279a2"]


def initials(name):
    parts = name.split()
    return (parts[0][0] + parts[-1][0]).upper()


def make_avatar(path, name, colour):
    img = Image.new("RGB", (400, 400), colour)
    draw = ImageDraw.Draw(img)
    try:
        font = ImageFont.truetype("/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf", 150)
    except OSError:
        font = ImageFont.load_default()
    text = initials(name)
    box = draw.textbbox((0, 0), text, font=font)
    draw.text(((400 - (box[2] - box[0])) / 2 - box[0], (400 - (box[3] - box[1])) / 2 - box[1]),
              text, fill="white", font=font)
    img.save(path, quality=88)


def main():
    random.seed(7)
    os.makedirs(os.path.join(HERE, "students"), exist_ok=True)
    os.makedirs(os.path.join(HERE, "data"), exist_ok=True)

    for i, (name, sid, _absences, _late) in enumerate(STUDENTS):
        make_avatar(os.path.join(HERE, "students", name + ".jpg"), name, PALETTE[i % len(PALETTE)])

    with open(os.path.join(HERE, "student_db.csv"), "w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh)
        w.writerow([
            "Enter Your Name in English (First, Second and Last Names)",
            "Enter Your ID",
            "Upload Your Personal Photo (Please JPG format)",
            "Email",
            "ParentPhone",
        ])
        for name, sid, _a, _l in STUDENTS:
            w.writerow([
                name,
                sid,
                name + ".jpg",
                name.lower().replace(" ", ".") + "@student.example.edu",
                "+2010000000%02d" % int(sid[-2:]),
            ])

    start = date(2026, 9, 5)
    for course in COURSES:
        rows = []
        for week in range(1, WEEKS + 1):
            for idx, (name, sid, absences, late) in enumerate(STUDENTS):
                # spread the absences over the term, keep week 1 attended by everyone
                absent_weeks = set()
                pool = list(range(2, WEEKS + 1))
                random.Random(hash((name, course)) & 0xFFFF).shuffle(pool)
                absent_weeks = set(pool[:absences])
                if week in absent_weeks:
                    continue
                hour = 12 if (idx + week) % (late + 2 if late else 99) else 13
                if late and (idx + week) % 3 == 0:
                    arrival = "13:0%d:00" % (week % 6)
                else:
                    arrival = "%02d:%02d:00" % (hour, (idx * 3) % 60)
                rows.append({
                    "Name": name.upper(),
                    "Date": (start + timedelta(days=7 * (week - 1))).isoformat(),
                    "ArrivalTime": arrival,
                    "DepartureTime": arrival,
                    "Week": week,
                    "Confidence": 92 + (idx % 8),
                    "Status": "Present",
                })
        out = os.path.join(HERE, "data", course.replace(" ", "_") + ".csv")
        with open(out, "w", newline="", encoding="utf-8") as fh:
            w = csv.DictWriter(fh, fieldnames=["Name", "Date", "ArrivalTime", "DepartureTime",
                                               "Week", "Confidence", "Status"])
            w.writeheader()
            w.writerows(rows)
        print("wrote", out, len(rows), "rows")


if __name__ == "__main__":
    main()
