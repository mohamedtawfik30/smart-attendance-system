import cv2
from deepface import DeepFace
import pandas as pd
import os
import time
import sys
from datetime import datetime
from PIL import Image, ImageDraw, ImageFont
import arabic_reshaper
from bidi.algorithm import get_display
import numpy as np

# 1. إعداد المسارات الذكية
script_directory = os.path.dirname(os.path.abspath(__file__))
students_database_path = os.path.join(script_directory, "students_db") 
students_info_dataset = os.path.join(script_directory, "StudentPicsDataset (1).csv")

# استقبال البيانات المرسلة من R Shiny
# sys.argv[1] -> الأسبوع
# sys.argv[2] -> المادة (تستخدم لتحديد اسم الملف)
current_session_week = sys.argv[1] if len(sys.argv) > 1 else "Week Not Defined"
current_session_course = sys.argv[2] if len(sys.argv) > 2 else "General_Attendance"

# --- التعديل الجوهري: ربط اسم المادة بالملف الـ CSV الموجود بالفعل ---
attendance_log_file = os.path.join(script_directory, f"{current_session_course}.csv")

print(f"--- System Started ---")
print(f"📝 Logging session for: {current_session_course}")
print(f"📍 Data will be appended to: {attendance_log_file}")

# تحميل خط يدعم العربية من الويندوز
try:
    font_arabic = ImageFont.truetype("arial.ttf", 24)
except:
    font_arabic = ImageFont.load_default()

# دالة مساعدة لعرض العربي بشكل صحيح (معدول ومشبك)
def draw_arabic_text(frame, text, position, color=(0, 255, 0)):
    reshaped_text = arabic_reshaper.reshape(text)
    bidi_text = get_display(reshaped_text)
    img_pil = Image.fromarray(cv2.cvtColor(frame, cv2.COLOR_BGR2RGB))
    draw = ImageDraw.Draw(img_pil)
    draw.text(position, bidi_text, font=font_arabic, fill=color)
    return cv2.cvtColor(np.array(img_pil), cv2.COLOR_RGB2BGR)

# 2. وظيفة التحقق من الصور
def validate_database_images(folder_path):
    if not os.path.exists(folder_path):
        print(f"❌ Folder {folder_path} not found!")
        return
    valid_count = len([f for f in os.listdir(folder_path) if f.lower().endswith(('.jpg', '.png'))])
    print(f"✅ Database Ready with {valid_count} images.")

# 3. تحميل بيانات الطلاب (لقراءة الأسامي العربي)
try:
    df_students_reference = pd.read_csv(students_info_dataset, encoding='utf-8-sig')
except:
    df_students_reference = pd.read_csv(students_info_dataset, encoding='cp1256')

def lookup_student_name(student_id):
    try:
        clean_id = str(student_id).strip().split('.')[0]
        match = df_students_reference[df_students_reference['Student ID'].astype(str).str.contains(clean_id)]
        return match.iloc[0]['Student Name'] if not match.empty else "غير معروف"
    except:
        return "غير معروف"
    
    identity_check_counter = 0
last_detected_id = None

# 4. تشغيل النظام
def run_attendance_system():
    validate_database_images(students_database_path)
    
    video_capture = cv2.VideoCapture(0)
    last_recorded_id = None
    last_recorded_mood = None
    
    current_display_name = "Searching..."
    current_display_mood = "..."

    while True:
        ret, frame = video_capture.read()
        if not ret: break

        # واجهة الكاميرا
        cv2.rectangle(frame, (0, 0), (640, 85), (0, 0, 0), -1)
        cv2.putText(frame, f"LIVE: {current_session_course} ({current_session_week})", (15, 20), 
                    cv2.FONT_HERSHEY_SIMPLEX, 0.5, (255, 255, 255), 1)
        
        # عرض الاسم العربي من الـ CSV
        frame = draw_arabic_text(frame, f" Student: {current_display_name}", (15, 35))
        cv2.putText(frame, f"Mood: {current_display_mood}", (15, 75),  
                    cv2.FONT_HERSHEY_SIMPLEX, 0.6, (255, 255, 0), 2)

        if int(time.time() * 10) % 10 == 0:
            try:
                recognition_results = DeepFace.find(img_path=frame, 
                                                   db_path=students_database_path, 
                                                   model_name='Facenet512', 
                                                   enforce_detection=False,
                                                   detector_backend='retinaface', 
                                                   align=True,
                                                   silent=True)

                if len(recognition_results) > 0 and not recognition_results[0].empty:
                    match_distance = recognition_results[0].iloc[0]['distance']
                    
                    if match_distance < 0.28:
                        image_identity = recognition_results[0].iloc[0]['identity']
                        student_id = os.path.basename(image_identity).split('.')[0]
                        current_display_name = lookup_student_name(student_id)
                        
                        mood_analysis = DeepFace.analyze(frame, actions=['emotion'], 
                                                         enforce_detection=False, silent=True)
                        current_display_mood = mood_analysis[0]['dominant_emotion']

                        # التسجيل فقط عند تغيير الشخص أو الحالة
                        if student_id != last_recorded_id or current_display_mood != last_recorded_mood:
                            attendance_data = {
                                'Student_ID': student_id, 
                                'Name': current_display_name, 
                                'Course': current_session_course, 
                                'Week': current_session_week,     
                                'Date': datetime.now().strftime("%Y-%m-%d"),
                                'Time': datetime.now().strftime("%H:%M:%S"),
                                'Mood': current_display_mood
                            }
                            
                            # الحفظ في الملف المخصص للمادة (Append mode)
                            file_exists = os.path.exists(attendance_log_file)
                            pd.DataFrame([attendance_data]).to_csv(attendance_log_file, 
                                          mode='a', 
                                          header=not file_exists, 
                                          index=False, 
                                          encoding='utf-8-sig')
                            
                            last_recorded_id = student_id
                            last_recorded_mood = current_display_mood
                            print(f"✔️ Registered in {current_session_course}.csv: {current_display_name}")
            except Exception as e:
                pass

        cv2.imshow('Smart Atttendance ', frame)
        if cv2.waitKey(1) & 0xFF == ord('q'): break

    video_capture.release()
    cv2.destroyAllWindows()

if __name__ == "__main__":
    run_attendance_system()