// Command gen writes src/fit/tables.sls from the profile that
// github.com/muktihari/fit ships.
package main

import (
	"fmt"
	"log"
	"math"
	"sort"
	"strconv"
	"strings"

	"github.com/muktihari/fit/profile"
	"github.com/muktihari/fit/profile/basetype"
	"github.com/muktihari/fit/profile/factory"
	"github.com/muktihari/fit/profile/typedef"
	"github.com/muktihari/fit/proto"
)

// The messages an activity, workout or course file holds.
var messages = []typedef.MesgNum{
	typedef.MesgNumFileId,
	typedef.MesgNumDeviceSettings,
	typedef.MesgNumUserProfile,
	typedef.MesgNumZonesTarget,
	typedef.MesgNumSport,
	typedef.MesgNumSession,
	typedef.MesgNumLap,
	typedef.MesgNumRecord,
	typedef.MesgNumEvent,
	typedef.MesgNumDeviceInfo,
	typedef.MesgNumWorkout,
	typedef.MesgNumWorkoutStep,
	typedef.MesgNumCourse,
	typedef.MesgNumCoursePoint,
	typedef.MesgNumActivity,
	typedef.MesgNumFileCreator,
	typedef.MesgNumTrainingFile,
	typedef.MesgNumHrv,
	typedef.MesgNumLength,
	typedef.MesgNumHr,
	typedef.MesgNumSegmentLap,
	typedef.MesgNumTimestampCorrelation,
	typedef.MesgNumFieldDescription,
	typedef.MesgNumDeveloperDataId,
	typedef.MesgNumTimeInZone,
	typedef.MesgNumSet,
	typedef.MesgNumSplit,
	typedef.MesgNumSplitSummary,
}

type enumValue struct {
	number uint64
	name   string
}

type named interface {
	~uint8 | ~uint16 | ~uint32
	String() string
}

func values[T named](list []T) []enumValue {
	out := make([]enumValue, len(list))
	for i, v := range list {
		out[i] = enumValue{uint64(v), v.String()}
	}
	return out
}

// Types whose values are names. A type the chosen messages use must be here
// or in numeric.
func enums() map[string][]enumValue {
	return map[string][]enumValue{
		"activity":                   values(typedef.ListActivity()),
		"activity_level":             values(typedef.ListActivityLevel()),
		"activity_subtype":           values(typedef.ListActivitySubtype()),
		"activity_type":              values(typedef.ListActivityType()),
		"ant_network":                values(typedef.ListAntNetwork()),
		"antplus_device_type":        values(typedef.ListAntplusDeviceType()),
		"auto_activity_detect":       values(typedef.ListAutoActivityDetect()),
		"auto_sync_frequency":        values(typedef.ListAutoSyncFrequency()),
		"autoscroll":                 values(typedef.ListAutoscroll()),
		"backlight_mode":             values(typedef.ListBacklightMode()),
		"battery_status":             values(typedef.ListBatteryStatus()),
		"ble_device_type":            values(typedef.ListBleDeviceType()),
		"body_location":              values(typedef.ListBodyLocation()),
		"camera_event_type":          values(typedef.ListCameraEventType()),
		"course_point":               values(typedef.ListCoursePoint()),
		"date_mode":                  values(typedef.ListDateMode()),
		"day_of_week":                values(typedef.ListDayOfWeek()),
		"display_heart":              values(typedef.ListDisplayHeart()),
		"display_measure":            values(typedef.ListDisplayMeasure()),
		"display_orientation":        values(typedef.ListDisplayOrientation()),
		"display_position":           values(typedef.ListDisplayPosition()),
		"display_power":              values(typedef.ListDisplayPower()),
		"event":                      values(typedef.ListEvent()),
		"event_type":                 values(typedef.ListEventType()),
		"exercise_category":          values(typedef.ListExerciseCategory()),
		"favero_product":             values(typedef.ListFaveroProduct()),
		"file":                       values(typedef.ListFile()),
		"fit_base_type":              baseTypes(),
		"fit_base_unit":              values(typedef.ListFitBaseUnit()),
		"garmin_product":             values(typedef.ListGarminProduct()),
		"gender":                     values(typedef.ListGender()),
		"hr_type":                    values(typedef.ListHrType()),
		"hr_zone_calc":               values(typedef.ListHrZoneCalc()),
		"intensity":                  values(typedef.ListIntensity()),
		"language":                   values(typedef.ListLanguage()),
		"lap_trigger":                values(typedef.ListLapTrigger()),
		"length_type":                values(typedef.ListLengthType()),
		"local_device_type":          values(typedef.ListLocalDeviceType()),
		"manufacturer":               values(typedef.ListManufacturer()),
		"fitness_equipment_state":    values(typedef.ListFitnessEquipmentState()),
		"comm_timeout_type":          values(typedef.ListCommTimeoutType()),
		"dive_alert":                 values(typedef.ListDiveAlert()),
		"mesg_num":                   values(typedef.ListMesgNum()),
		"pwr_zone_calc":              values(typedef.ListPwrZoneCalc()),
		"radar_threat_level_type":    values(typedef.ListRadarThreatLevelType()),
		"rider_position_type":        values(typedef.ListRiderPositionType()),
		"session_trigger":            values(typedef.ListSessionTrigger()),
		"set_type":                   values(typedef.ListSetType()),
		"side":                       values(typedef.ListSide()),
		"source_type":                values(typedef.ListSourceType()),
		"split_type":                 values(typedef.ListSplitType()),
		"sport":                      values(typedef.ListSport()),
		"sport_event":                values(typedef.ListSportEvent()),
		"stroke_type":                values(typedef.ListStrokeType()),
		"sub_sport":                  values(typedef.ListSubSport()),
		"swim_stroke":                values(typedef.ListSwimStroke()),
		"switch":                     values(typedef.ListSwitch()),
		"tap_sensitivity":            values(typedef.ListTapSensitivity()),
		"time_mode":                  values(typedef.ListTimeMode()),
		"time_zone":                  values(typedef.ListTimeZone()),
		"timer_trigger":              values(typedef.ListTimerTrigger()),
		"watchface_mode":             values(typedef.ListWatchfaceMode()),
		"water_type":                 values(typedef.ListWaterType()),
		"wkt_step_duration":          values(typedef.ListWktStepDuration()),
		"wkt_step_target":            values(typedef.ListWktStepTarget()),
		"workout_equipment":          values(typedef.ListWorkoutEquipment()),
		"analog_watchface_layout":    values(typedef.ListAnalogWatchfaceLayout()),
		"digital_watchface_layout":   values(typedef.ListDigitalWatchfaceLayout()),
		"sensor_type":                values(typedef.ListSensorType()),
		"segment_lap_status":         values(typedef.ListSegmentLapStatus()),
		"segment_leaderboard_type":   values(typedef.ListSegmentLeaderboardType()),
		"dive_gas_mode":              values(typedef.ListDiveGasMode()),
		"dive_gas_status":            values(typedef.ListDiveGasStatus()),
		"bike_light_beam_angle_mode": values(typedef.ListBikeLightBeamAngleMode()),
	}
}

func baseTypes() []enumValue {
	out := []enumValue{}
	for _, b := range basetype.List() {
		out = append(out, enumValue{uint64(b), b.String()})
	}
	return out
}

// Types whose values are numbers, flags or times.
var numeric = map[string]bool{
	"bool": true, "byte": true, "enum": true, "float32": true, "float64": true,
	"sint8": true, "sint16": true, "sint32": true, "sint64": true, "string": true,
	"uint8": true, "uint8z": true, "uint16": true, "uint16z": true,
	"uint32": true, "uint32z": true, "uint64": true, "uint64z": true,
	"date_time": true, "local_date_time": true, "localtime_into_day": true,
	"time_into_day": true, "device_index": true, "message_index": true,
	"left_right_balance": true, "left_right_balance_100": true,
	"user_local_id": true, "weight": true, "activity_class": true,
	"language_bits_0": true, "sport_bits_0": true, "workout_capabilities": true,
	"course_capabilities": true, "connectivity_capabilities": true,
	"file_flags": true, "workout_hr": true, "workout_power": true,
}

var enumTypes = enums()
var used = map[string]bool{}

func symbol(s string) string {
	s = strings.ReplaceAll(s, "_", "-")
	for _, r := range s {
		if !(r >= 'a' && r <= 'z' || r >= 'A' && r <= 'Z' || r >= '0' && r <= '9' || r == '-') {
			log.Fatalf("name %q is not a plain symbol", s)
		}
	}
	if s == "" || s[0] >= '0' && s[0] <= '9' || s[0] == '-' {
		return "|" + s + "|"
	}
	return s
}

func typeName(t profile.ProfileType) string {
	name := t.String()
	if _, ok := enumTypes[name]; ok {
		used[name] = true
	} else if !numeric[name] {
		log.Fatalf("unclassified type %q", name)
	}
	return symbol(name)
}

func number(x float64) string {
	if x == math.Trunc(x) {
		return strconv.FormatInt(int64(x), 10)
	}
	return strconv.FormatFloat(x, 'g', -1, 64)
}

func units(s string) string {
	if s == "" {
		return "#f"
	}
	for _, r := range s {
		if r < ' ' || r > '~' || r == '"' || r == '\\' {
			log.Fatalf("units %q are not plain text", s)
		}
	}
	return `"` + s + `"`
}

func components(list []proto.Component) string {
	parts := make([]string, len(list))
	for i, c := range list {
		accumulate := "#f"
		if c.Accumulate {
			accumulate = "#t"
		}
		parts[i] = fmt.Sprintf("#(%d %d %s %s %s)", c.FieldNum, c.Bits, number(c.Scale), number(c.Offset), accumulate)
	}
	return "(" + strings.Join(parts, " ") + ")"
}

func subfields(list []proto.SubField) string {
	parts := make([]string, len(list))
	for i, s := range list {
		maps := make([]string, len(s.Maps))
		for j, m := range s.Maps {
			maps[j] = fmt.Sprintf("(%d . %d)", m.RefFieldNum, m.RefFieldValue)
		}
		parts[i] = fmt.Sprintf("\n     #(%s %s %s %s %s %s (%s))", symbol(s.Name), typeName(s.Type),
			number(s.Scale), number(s.Offset), units(s.Units), components(s.Components), strings.Join(maps, " "))
	}
	return "(" + strings.Join(parts, "") + ")"
}

// The decoder looks up the field each component writes without checking that
// the message has it.
func checkComponents(num typedef.MesgNum, fields []proto.Field) {
	defined := map[byte]bool{}
	for _, f := range fields {
		defined[f.Num] = true
	}
	for _, f := range fields {
		list := append([]proto.Component{}, f.Components...)
		for _, s := range f.SubFields {
			list = append(list, s.Components...)
		}
		for _, c := range list {
			if !defined[c.FieldNum] {
				log.Fatalf("message %v field %d writes the undefined field %d", num, f.Num, c.FieldNum)
			}
		}
	}
}

const header = `#!chezscheme
;; Generated by gen/main.go; do not edit.
;;
;; The message, field and type numbers and names are taken from
;; github.com/muktihari/fit, profile version %d, whose licence requires this
;; notice with them:
;;
;; BSD 3-Clause License
;;
;; Copyright (c) 2023, Hikmatulloh Hari Mukti
;;
;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions are met:
;;
;; 1. Redistributions of source code must retain the above copyright notice, this
;;    list of conditions and the following disclaimer.
;;
;; 2. Redistributions in binary form must reproduce the above copyright notice,
;;    this list of conditions and the following disclaimer in the documentation
;;    and/or other materials provided with the distribution.
;;
;; 3. Neither the name of the copyright holder nor the names of its
;;    contributors may be used to endorse or promote products derived from
;;    this software without specific prior written permission.
;;
;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
;; AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;; DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
;; FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
;; DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
;; SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
;; CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
;; OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
;; OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
`

func main() {
	fmt.Printf(header, profile.Version)
	fmt.Print("\n(library (fit tables)\n  (export message-table type-table)\n  (import (chezscheme))\n\n")

	// (number name field ...), a field being
	// #(number name type array? scale offset units components subfields).
	fmt.Print("(define message-table\n  '(")
	for _, num := range messages {
		mesg := factory.StandardFactory().CreateMesg(num)
		if len(mesg.Fields) == 0 {
			log.Fatalf("message %v has no fields", num)
		}
		checkComponents(num, mesg.Fields)
		fields := make([]proto.Field, len(mesg.Fields))
		copy(fields, mesg.Fields)
		sort.Slice(fields, func(i, j int) bool { return fields[i].Num < fields[j].Num })
		fmt.Printf("\n   (%d %s", num, symbol(num.String()))
		for _, f := range fields {
			array := "#f"
			if f.Array {
				array = "#t"
			}
			fmt.Printf("\n    #(%d %s %s %s %s %s %s %s %s)", f.Num, symbol(f.Name), typeName(f.Type), array,
				number(f.Scale), number(f.Offset), units(f.Units), components(f.Components), subfields(f.SubFields))
		}
		fmt.Print(")")
	}
	fmt.Print("))\n\n")

	// (type (value . name) ...)
	names := make([]string, 0, len(used))
	for name := range used {
		names = append(names, name)
	}
	sort.Strings(names)
	fmt.Print("(define type-table\n  '(")
	for _, name := range names {
		fmt.Printf("\n   (%s", symbol(name))
		list := enumTypes[name]
		sort.Slice(list, func(i, j int) bool { return list[i].number < list[j].number })
		for i, v := range list {
			if i%4 == 0 {
				fmt.Print("\n   ")
			}
			fmt.Printf(" (%d . %s)", v.number, symbol(v.name))
		}
		fmt.Print(")")
	}
	fmt.Print("))\n)\n")
}
