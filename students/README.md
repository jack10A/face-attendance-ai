# students/

The face database. `engine.py` reads every image in this folder and treats the
file name, without its extension, as the student's name:

```
students/Jane Doe.jpg      ->  recognised as "JANE DOE"
students/Ahmed Ali.png     ->  recognised as "AHMED ALI"
```

- One clear, front-facing photo per student. The name has to match the roster in
  `student_db.csv`, because the CSV row is what attendance is written against.
- Supported extensions: `.jpg`, `.jpeg`, `.png`. Anything else is ignored.
- If this folder is empty the dashboard refuses to launch the camera and says
  so, instead of opening a window that can never recognise anyone.
- Face encodings are cached in `data/encodings_jitter.pickle` and rebuilt when
  the set of files changes. Adding a photo is enough to force a rebuild.

These are photographs of real people. Keep them out of git unless the students
have agreed to it, and do not commit them to a public repository.
