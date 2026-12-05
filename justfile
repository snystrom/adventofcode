YEAR := "2026"

nd day:
    @mkdir -p "{{YEAR}}/day{{day}}"
    @touch "{{YEAR}}/day{{day}}/day{{day}}.R"
