import tkinter as tk
from tkinter import messagebox
import subprocess
import os

def resolver_tareas():
    # 1. Obtener datos de la interfaz
    try:
        np = int(entry_personas.get())
        nt = int(entry_tareas.get())
        if np <= 0 or nt <= 0:
            raise ValueError
    except ValueError:
        messagebox.showerror("Error", "Por favor, ingresa números válidos mayores a cero.")
        return

    # 2. Recolectar reglas (por simplicidad en este ejemplo, tomamos textos de inputs)
    # En un entorno real, aquí usarías comboboxes o checkboxes
    reglas = []
    # Ejemplo de regla: Prohibir persona 1 tarea 2
    if entry_prohibir_p.get() and entry_prohibir_t.get():
        reglas.append(f"Prohibido,{entry_prohibir_p.get()},{entry_prohibir_t.get()}")

    # 3. Preparar el comando para Haskell
    # Unimos todo en un string separado por ';'
    entrada_haskell = f"{np};{nt};" + ";".join(reglas) + "\n"

    try:
        # Ejecutar el .exe de Haskell y enviarle los datos
        # NOTA: Cambia "Logica.exe" por el nombre de tu ejecutable compilado
        proceso = subprocess.Popen(
            ["Logica.exe"], 
            stdin=subprocess.PIPE, 
            stdout=subprocess.PIPE, 
            text=True
        )
        salida, _ = proceso.communicate(input=entrada_haskell)
        
        # 4. Procesar la respuesta de Haskell
        salida = salida.strip()
        if salida == "NO_SOLUCION":
            resultado_texto.set("No existe una asignación válida con esas reglas.")
        elif salida.startswith("SOLUCION:"):
            # Limpiamos el string y lo hacemos legible
            asignaciones = salida.replace("SOLUCION:", "").strip("|").split("|")
            texto_final = "Asignación sugerida:\n\n"
            for asig in asignaciones:
                tarea, persona = asig.split(":")
                texto_final += f"• {tarea}  -->  {persona}\n"
            resultado_texto.set(texto_final)
        else:
            resultado_texto.set(f"Error inesperado: {salida}")

    except FileNotFoundError:
        messagebox.showerror("Error", "No se encontró el ejecutable de Haskell. Asegúrate de compilarlo primero.")
    except Exception as e:
        messagebox.showerror("Error", f"Ocurrió un error: {e}")

# --- Configuración de la Ventana (Tkinter) ---
ventana = tk.Tk()
ventana.title("Sistema de Asignación de Tareas - Haskell + Python")
ventana.geometry("500x600")
ventana.configure(padx=20, pady=20)

# Título
tk.Label(ventana, text="Configuración del Problema", font=("Arial", 14, "bold")).pack(pady=10)

# Inputs básicos
frame_basicos = tk.Frame(ventana)
frame_basicos.pack(pady=5)
tk.Label(frame_basicos, text="Número de Personas:").grid(row=0, column=0, sticky="e", pady=5)
entry_personas = tk.Entry(frame_basicos, width=10)
entry_personas.grid(row=0, column=1, pady=5)

tk.Label(frame_basicos, text="Número de Tareas:").grid(row=1, column=0, sticky="e", pady=5)
entry_tareas = tk.Entry(frame_basicos, width=10)
entry_tareas.grid(row=1, column=1, pady=5)

# Sección de Reglas
tk.Label(ventana, text="Reglas Adicionales (Opcional)", font=("Arial", 12, "bold")).pack(pady=(20, 5))

frame_reglas = tk.Frame(ventana)
frame_reglas.pack(pady=5)

tk.Label(frame_reglas, text="Prohibir: Persona N°").grid(row=0, column=0, pady=5)
entry_prohibir_p = tk.Entry(frame_reglas, width=5)
entry_prohibir_p.grid(row=0, column=1, pady=5)
tk.Label(frame_reglas, text="haga Tarea N°").grid(row=0, column=2, pady=5)
entry_prohibir_t = tk.Entry(frame_reglas, width=5)
entry_prohibir_t.grid(row=0, column=3, pady=5)

# Botón de Resolver
btn_resolver = tk.Button(ventana, text="Resolver Asignación", font=("Arial", 12, "bold"), bg="#4CAF50", fg="white", command=resolver_tareas)
btn_resolver.pack(pady=20)

# Resultado
tk.Label(ventana, text="Resultado:", font=("Arial", 12, "bold")).pack()
resultado_texto = tk.StringVar()
lbl_resultado = tk.Label(ventana, textvariable=resultado_texto, justify="left", font=("Courier", 11), bg="#f0f0f0", relief="sunken", padx=10, pady=10)
lbl_resultado.pack(fill="both", expand=True)

ventana.mainloop()