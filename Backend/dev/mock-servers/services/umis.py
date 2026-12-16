"""UMIS (Tamil Nadu student records) mock: GET /umis/api/ADWD/BusPass/{mobileNumber}.

The last digit of the mobile number picks the case:
  0 → 204, no record          1 → one record, studying
  2 → two siblings, studying  3 → one record, "Course Completed"
  9 → 500                     anything else → one record, studying
An override replaces the answer: {"service": "umis", "extract": "path.4", "value": "9876543212",
  "response": {"status": 200, "students": [...]}}; "status" alone gives that HTTP status with no body.
"""


def _student(mobile, name, status="Studying in this institute"):
    return {
        "studentName": name,
        "gender": "Female",
        "emailId": name.lower().replace(" ", ".") + "@example.com",
        "mobileNumber": mobile,
        "communicationPostalAddress": "12 Gandhi Street",
        "communicationAddressDistrict": "Chennai",
        "communicationAddressVillage": "Adyar",
        "currentStatusOfStudent": status,
        "instituteId": "INST001",
        "instituteName": "Government Arts College",
        "academicYearOfJoining": "2024",
    }


def _students_for(mobile):
    last = mobile[-1:] if mobile else ""
    if last == "0":
        return 204, None
    if last == "9":
        return 500, {"error": "UMIS internal error"}
    if last == "2":
        return 200, [_student(mobile, "Kavya Raman"), _student(mobile, "Arjun Raman")]
    if last == "3":
        return 200, [_student(mobile, "Meena Kumar", "Course Completed")]
    return 200, [_student(mobile, "Priya Selvam")]


def handle(handler, path, body):
    del body
    parts = [p for p in path.strip("/").split("/") if p]
    if len(parts) < 5 or parts[1:4] != ["api", "ADWD", "BusPass"]:
        return handler._json({"error": "not found"}, status=404)
    mobile = parts[4]
    status, students = _students_for(mobile)

    override_status, extra = handler._get_override("umis", mobile)
    if override_status is not None or extra:
        status = int(override_status) if override_status is not None else 200
        students = extra.get("students", students if status == 200 else None)

    if students is None:
        return handler._raw(status, "application/json", b"")
    return handler._json(students, status=status)
